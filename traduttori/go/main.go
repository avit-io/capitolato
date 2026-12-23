// Command go writes, from the data of a specification on stdin, tests that use rapid.
//
//	capitolato scorta.capitolato | go run . -package leggi > leggi/scorta.go
//
// What it writes knows no type of the project: a type of the specification is a type parameter.
// It takes an operation to be free to change what it is given, as Go often does.  So a law reads
// what it wants from a value before it gives it away, and where two would change the same value,
// it asks the project for a copy.  For the same reason a value that operations make is often a
// pointer, and == would say whether it is the same one: whether two are equal, it asks too.
package main

import (
	"bytes"
	"encoding/json"
	"flag"
	"fmt"
	"go/format"
	"go/token"
	"io"
	"os"
	"slices"
	"strings"
	"unicode"
)

type Spec struct {
	Version int      `json:"capitolato"`
	Name    string   `json:"specifica"`
	Types   []string `json:"tipi"`
	Ops     []Op     `json:"operazioni"`
	Laws    []Law    `json:"leggi"`
}

type Op struct {
	Name  string   `json:"op"`
	Takes []string `json:"prende"`
	Gives string   `json:"dà"`
}

type Law struct {
	Name    string      `json:"legge"`
	ForAll  [][2]string `json:"per-ogni"`
	If      []Condition `json:"se"`
	Equal   [2]Term     `json:"uguali"`
	Happens []Condition `json:"deve-capitare"`
}

// Condition is one of the two.
type Condition struct {
	Equal     *[2]Term `json:"uguali"`
	Different *[2]Term `json:"diversi"`
}

// Term is a name, a value (a number or a boolean), or an operation of terms.
type Term struct {
	Name  string `json:"nome"`
	Value any    `json:"valore"`
	Op    string `json:"op"`
	Of    []Term `json:"di"`
}

// enough says how often what has to happen does: once in so many cases.  Once in all is not
// enough, for it may be by chance, and then the test is green one day and red the next.
const enough = 20

func main() {
	pkg := flag.String("package", "leggi", "the package of what is written")
	flag.Parse()
	if err := run(os.Stdin, os.Stdout, *pkg); err != nil {
		fmt.Fprintln(os.Stderr, "capitolato/go:", err)
		os.Exit(1)
	}
}

func run(in io.Reader, out io.Writer, pkg string) error {
	var spec Spec
	if err := json.NewDecoder(in).Decode(&spec); err != nil {
		return err
	}
	if spec.Version != 1 {
		return fmt.Errorf("version %d is not known", spec.Version)
	}
	text, err := spec.write(pkg)
	if err != nil {
		return err
	}
	_, err = out.Write(text)
	return err
}

// printer writes a line.
type printer func(format string, args ...any)

func (s Spec) write(pkg string) ([]byte, error) {
	var b bytes.Buffer
	p := func(format string, args ...any) { fmt.Fprintf(&b, format+"\n", args...) }

	p("// Code generated from %s. DO NOT EDIT.\n", s.Name)
	p("package %s\n", pkg)
	p("import (\n\"testing\"\n\n\"pgregory.net/rapid\"\n)\n")

	p("// Fornito lega le parole di %s al modello, e dal modello pesca i casi.", s.Name)
	p("// Un'operazione può modificare ciò che riceve: dopo, le leggi non lo usano più.")
	p("type Fornito%s interface {", s.params())
	for _, op := range s.Ops {
		takes := make([]string, len(op.Takes))
		for i, t := range op.Takes {
			takes[i] = goType(t)
		}
		p("%s(%s) %s", camel(op.Name), strings.Join(takes, ", "), goType(op.Gives))
	}
	p("")
	for _, c := range s.cases() {
		p("%s() *rapid.Generator[%s]", c[0], goType(c[1]))
	}
	for i, t := range s.copied() {
		if i == 0 {
			p("\n// Uguale a quello che riceve; cambiare l'uno non cambia l'altro.")
		}
		p("Copia%s(%s) %s", camel(t), t, t)
	}
	for _, t := range s.Types {
		if s.made(t) && s.compared(t) {
			p("\n// Se due valori sono uguali per chi li usa, anche se non sono lo stesso.")
			p("Uguali%s(%s, %s) bool", camel(t), t, t)
		}
	}
	p("}\n")

	p("// Prova prova ogni legge di %s.", s.Name)
	p("func Prova%s(t *testing.T, f Fornito%s) {", s.params(), brackets(s.Types))
	for _, l := range s.Laws {
		p("t.Run(%q, func(t *testing.T) { prova%s(t, f) })", l.Name, camel(l.Name))
	}
	p("}")

	for _, l := range s.Laws {
		s.writeLaw(p, l)
	}
	return format.Source(b.Bytes())
}

func (s Spec) writeLaw(p printer, l Law) {
	w := writer{s, l, s.changedTwice(l)}
	first, then := l.Equal[0], l.Equal[1]
	if s.changes(first) && !s.changes(then) {
		first, then = then, first
	}

	p("\nfunc prova%s%s(t *testing.T, f Fornito%s) {", camel(l.Name), s.params(), brackets(s.Types))
	if len(l.Happens) > 0 {
		p("provati := 0")
	}
	for i := range l.Happens {
		p("%s := 0", counter(l, i))
	}
	p("rapid.Check(t, func(t *rapid.T) {")
	for _, v := range l.ForAll {
		if l.uses(v[0]) {
			p("%s := f.%s().Draw(t, %q)", variable(v[0]), caseOf(s, v), v[0])
		}
	}
	for _, c := range l.If {
		p("if %s {\nt.Skip(\"la legge non ne parla\")\n}", w.condition(c, true))
	}
	if len(l.Happens) > 0 {
		p("provati++")
	}
	for i, c := range l.Happens {
		p("if %s {\n%s++\n}", w.condition(c, false), counter(l, i))
	}
	p("")

	// What is not a name or a value gets a name, that says when it is read.
	names := [2]string{"uno", "altro"}
	if s.changes(then) && !s.changes(first) {
		names = [2]string{"prima", "dopo"}
	}
	var said, args []string
	sides := [2]string{}
	for i, side := range [2]Term{first, then} {
		sides[i] = w.term(side)
		switch {
		case side.Op != "":
			name := free(l, names[i])
			p("%s := %s", name, sides[i])
			said, args = append(said, sides[i]+" è %v"), append(args, name)
			sides[i] = name
		case side.Name != "":
			said, args = append(said, sides[i]+" è %v"), append(args, sides[i])
		default:
			said = append(said, "e doveva essere "+sides[i])
		}
	}
	if first.Value != nil {
		slices.Reverse(said)
	}
	p("if %s {", w.compare(sides[1], sides[0], then, first, true))
	p("t.Fatalf(%s)", strings.Join(append([]string{quote(strings.Join(said, ", "))}, args...), ", "))
	p("}\n})")
	for i, c := range l.Happens {
		p("if %s*%d < provati {\nt.Fatalf(%s, %s, provati)\n}", counter(l, i), enough,
			quote("i casi non provano la legge: "+w.condition(c, false)+" è capitato %d volte su %d"), counter(l, i))
	}
	p("}")
}

// quote is text as a string of Go, with the letters as they are.
func quote(text string) string { return `"` + strings.ReplaceAll(text, `"`, `\"`) + `"` }

func (s Spec) op(name string) (Op, bool) {
	i := slices.IndexFunc(s.Ops, func(op Op) bool { return op.Name == name })
	if i < 0 {
		return Op{}, false
	}
	return s.Ops[i], true
}

// changed are the values of the model that t gives to an operation that makes another of them:
// it may well change what it is given.
func (s Spec) changed(t Term) []string {
	var names []string
	op, known := s.op(t.Op)
	for i, inner := range t.Of {
		if known && inner.Name != "" && op.Takes[i] == op.Gives && slices.Contains(s.Types, op.Gives) {
			names = append(names, inner.Name)
		}
		names = append(names, s.changed(inner)...)
	}
	return names
}

func (s Spec) changes(t Term) bool { return len(s.changed(t)) > 0 }

// changedTwice are the names that l gives away more than once.
func (s Spec) changedTwice(l Law) []string {
	var all, twice []string
	for _, t := range l.terms() {
		for _, name := range s.changed(t) {
			if slices.Contains(all, name) {
				twice = append(twice, name)
			}
			all = append(all, name)
		}
	}
	return twice
}

// copied are the types of which some law needs a copy.
func (s Spec) copied() []string {
	var types []string
	for _, l := range s.Laws {
		for _, name := range s.changedTwice(l) {
			if t := s.typeOf(l, Term{Name: name}); !slices.Contains(types, t) {
				types = append(types, t)
			}
		}
	}
	return types
}

func (l Law) terms() []Term {
	terms := l.Equal[:]
	for _, c := range slices.Concat(l.If, l.Happens) {
		sides := c.sides()
		terms = append(slices.Clone(terms), sides[0], sides[1])
	}
	return terms
}

func (c Condition) sides() [2]Term {
	if c.Different != nil {
		return *c.Different
	}
	return *c.Equal
}

func (l Law) uses(name string) bool {
	return slices.ContainsFunc(l.terms(), func(t Term) bool { return t.uses(name) })
}

func (t Term) uses(name string) bool {
	return t.Name == name || slices.ContainsFunc(t.Of, func(inner Term) bool { return inner.uses(name) })
}

// writer writes the terms of a law.
type writer struct {
	spec  Spec
	law   Law
	twice []string
}

func (w writer) term(t Term) string {
	switch {
	case t.Value != nil:
		return fmt.Sprint(t.Value)
	case t.Op == "+":
		return w.term(t.Of[0]) + " + " + w.term(t.Of[1])
	case t.Op != "":
		op, _ := w.spec.op(t.Op)
		of := make([]string, len(t.Of))
		for i, inner := range t.Of {
			of[i] = w.term(inner)
			if inner.Name != "" && op.Takes[i] == op.Gives && slices.Contains(w.twice, inner.Name) {
				of[i] = fmt.Sprintf("f.Copia%s(%s)", camel(op.Gives), of[i])
			}
		}
		return fmt.Sprintf("f.%s(%s)", camel(t.Op), strings.Join(of, ", "))
	default:
		return variable(t.Name)
	}
}

// condition says c, or that it does not hold.
func (w writer) condition(c Condition, not bool) string {
	sides := c.sides()
	return w.compare(w.term(sides[0]), w.term(sides[1]), sides[0], sides[1], not != (c.Different != nil))
}

// compare says that a and b, written from x and y, are the same, or that they are not.
func (w writer) compare(a, b string, x, y Term, not bool) string {
	if t := w.spec.typeOf(w.law, x); w.spec.made(t) {
		same := fmt.Sprintf("f.Uguali%s(%s, %s)", camel(t), a, b)
		if not {
			return "!" + same
		}
		return same
	}
	if x.Value != nil {
		a, b, y = b, a, x
	}
	if value, ok := y.Value.(bool); ok {
		if value == not {
			return "!" + a
		}
		return a
	}
	if not {
		return a + " != " + b
	}
	return a + " == " + b
}

// made tells whether t is a type of the model that some operation makes.
func (s Spec) made(t string) bool {
	return slices.Contains(s.Types, t) && slices.ContainsFunc(s.Ops, func(op Op) bool { return op.Gives == t })
}

// compared tells whether some law compares two values of the type t.
func (s Spec) compared(t string) bool {
	return slices.ContainsFunc(s.Laws, func(l Law) bool {
		return s.typeOf(l, l.Equal[0]) == t ||
			slices.ContainsFunc(slices.Concat(l.If, l.Happens), func(c Condition) bool { return s.typeOf(l, c.sides()[0]) == t })
	})
}

// params are the type parameters.  Those that a law compares, and no operation makes, are comparable.
func (s Spec) params() string {
	params := make([]string, len(s.Types))
	for i, t := range s.Types {
		params[i] = t + " any"
		if s.compared(t) && !s.made(t) {
			params[i] = t + " comparable"
		}
	}
	return brackets(params)
}

// brackets are names as parameters.  Without a name there are none, for Go wants no empty ones.
func brackets(names []string) string {
	if len(names) == 0 {
		return ""
	}
	return "[" + strings.Join(names, ", ") + "]"
}

func (s Spec) typeOf(l Law, t Term) string {
	for _, v := range l.ForAll {
		if v[0] == t.Name {
			return v[1]
		}
	}
	op, _ := s.op(t.Op)
	return op.Gives
}

// cases are what the project draws, (NAME, TYPE): one for a type of the model, and one for each
// name of another type, for a number says nothing of what it counts.
func (s Spec) cases() [][2]string {
	var cases [][2]string
	for _, l := range s.Laws {
		for _, v := range l.ForAll {
			if c := [2]string{caseOf(s, v), v[1]}; l.uses(v[0]) && !slices.Contains(cases, c) {
				cases = append(cases, c)
			}
		}
	}
	return cases
}

func caseOf(s Spec, v [2]string) string {
	if slices.Contains(s.Types, v[1]) {
		return "Caso" + camel(v[1])
	}
	return "Caso" + camel(v[0])
}

func counter(l Law, i int) string {
	if len(l.Happens) == 1 {
		return "capitato"
	}
	return fmt.Sprintf("capitato%d", i+1)
}

// free is name, if no case of l has it already.
func free(l Law, name string) string {
	if slices.ContainsFunc(l.ForAll, func(v [2]string) bool { return variable(v[0]) == name }) {
		return free(l, name+"Valore")
	}
	return name
}

func goType(t string) string {
	switch t {
	case "Nat":
		return "int"
	case "Bool":
		return "bool"
	}
	return t
}

// variable is a name of a law as one of Go, that is not a word of Go, nor one used here.
func variable(name string) string {
	runes := []rune(camel(name))
	runes[0] = unicode.ToLower(runes[0])
	word := string(runes)
	if token.IsKeyword(word) || slices.Contains([]string{"t", "f", "rapid", "testing", "provati"}, word) ||
		strings.HasPrefix(word, "capitato") {
		return word + "_"
	}
	return word
}

// camel is a name of the specification as one that Go exports.
func camel(name string) string {
	var b strings.Builder
	up := true
	for _, r := range name {
		switch {
		case !unicode.IsLetter(r) && !unicode.IsDigit(r):
			up = true
		case up:
			b.WriteRune(unicode.ToUpper(r))
			up = false
		default:
			b.WriteRune(r)
		}
	}
	return b.String()
}
