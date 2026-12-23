// Command go writes, from the data of a specification on stdin, tests that use rapid.
//
//	capitolato scorta.capitolato | go run . -package leggi > leggi/scorta.go
//
// What it writes knows no type of the project: a type of the specification is a type parameter.
// It takes an operation to be free to change what it is given, as Go often does.  So a law reads
// what it wants from a value before it gives it away, and where two would change the same value,
// it asks the project for a copy.  For the same reason a value that operations make is often a
// pointer, and == would say whether it is the same one: whether two are equal, it asks too.
//
// The cases for which the conditions of a law do not hold are skipped, and rapid fails if those
// that are left are less than one in ten: a law is not green because nothing was tried.
//
// What a law says of every case at its beginning, rapid draws.  Where it says inside that there is
// something, or says something of every one, that is looked for in the world of its type: the
// cases of that type, and the values that the project lists.  A type has one world in a law.
// There a value is looked at many times, so whatever an operation could change is given as a copy.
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

// Law is what it says of every case, under conditions: its cases are under per-ogni, its
// conditions under se, and the rest is its end.
type Law struct {
	Name string `json:"legge"`
	Formula
}

// Formula is what is true or false of the names that are bound around it: one of these.
type Formula struct {
	Equal     *[2]Term    `json:"uguali"`
	Different *[2]Term    `json:"diversi"`
	Not       *Formula    `json:"non"`
	If        []Formula   `json:"se"`
	Then      *Formula    `json:"allora"`
	ForAll    [][2]string `json:"per-ogni"`
	Exists    [][2]string `json:"esiste"`
	Holds     *Formula    `json:"vale"`
	And       []Formula   `json:"e"`
	Or        []Formula   `json:"o"`
	Sure      *bool       `json:"vero"`
}

// Term is a name, a value (a number or a boolean), or an operation of terms.
type Term struct {
	Name  string `json:"nome"`
	Value any    `json:"valore"`
	Op    string `json:"op"`
	Of    []Term `json:"di"`
}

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
	if spec.Version != 1 && spec.Version != 2 {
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
	if s.looks() {
		p("import (\n\"slices\"\n\"testing\"\n\n\"pgregory.net/rapid\"\n)\n")
	} else {
		p("import (\n\"testing\"\n\n\"pgregory.net/rapid\"\n)\n")
	}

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
	for i, c := range s.lists() {
		if i == 0 {
			p("\n// Fra quali valori si cerca, dove una legge dice che ce n'è uno, o lo dice di ognuno.")
			p("// Chi fa il modello sa quali sono: più ne elenca, più il test dice.")
		}
		p("%s() []%s", c[0], goType(c[1]))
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
	if s.looks() {
		p("\n// esiste dice se fra i valori ce n'è uno di cui vale ciò che si chiede.")
		p("func esiste[T any](valori []T, vale func(T) bool) bool { return slices.ContainsFunc(valori, vale) }")
		p("\n// ogni dice se di ogni valore vale ciò che si chiede.")
		p("func ogni[T any](valori []T, vale func(T) bool) bool {")
		p("return !slices.ContainsFunc(valori, func(valore T) bool { return !vale(valore) })\n}")
	}
	return format.Source(b.Bytes())
}

func (s Spec) writeLaw(p printer, l Law) {
	w := writer{s, l, s.changedTwice(l)}

	p("\nfunc prova%s%s(t *testing.T, f Fornito%s) {", camel(l.Name), s.params(), brackets(s.Types))
	p("rapid.Check(t, func(t *rapid.T) {")
	for _, v := range l.ForAll {
		if l.uses(v[0]) {
			p("%s := f.%s().Draw(t, %q)", variable(v[0]), caseOf(s, v), v[0])
		}
	}
	for _, t := range l.worlds() {
		p("%s := %s", w.world(t), w.members(t))
	}
	for _, c := range l.If {
		p("if %s {\nt.Skip(\"la legge non ne parla\")\n}", w.fails(c))
	}
	p("")

	end := l.end()
	if !end.atom() {
		p("if %s {", w.fails(end))
		p("t.Fatal(%s)", quote("non vale: "+writer{s, l, nil}.says(end)))
		p("}\n})\n}")
		return
	}
	first, then := end.sides()[0], end.sides()[1]
	if s.changes(first) && !s.changes(then) {
		first, then = then, first
	}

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
		case end.Different != nil:
			said = append(said, "e non doveva essere "+sides[i])
		default:
			said = append(said, "e doveva essere "+sides[i])
		}
	}
	if first.Value != nil {
		slices.Reverse(said)
	}
	if end.Different != nil && len(args) == 2 {
		said = append(said, "e non dovevano essere uguali")
	}
	p("if %s {", w.compare(sides[1], sides[0], then, first, end.Different == nil))
	p("t.Fatalf(%s)", strings.Join(append([]string{quote(strings.Join(said, ", "))}, args...), ", "))
	p("}\n})\n}")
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

// changedTwice are the names that l gives away more than once.  Where l looks for something in a
// world, whatever it says there it says many times: so they are all the names that it gives away.
func (s Spec) changedTwice(l Law) []string {
	var all, twice []string
	for _, t := range l.terms() {
		for _, name := range s.changed(t) {
			if slices.Contains(all, name) || !l.plain() && !slices.Contains(twice, name) {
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

// terms are those that l compares: at its end, and then in its conditions.
func (l Law) terms() []Term {
	var terms []Term
	for _, f := range slices.Concat([]Formula{l.end()}, l.If) {
		for _, a := range f.atoms() {
			sides := a.sides()
			terms = append(terms, sides[0], sides[1])
		}
	}
	return terms
}

// end is what l says at its end, after its cases and its conditions.
func (l Law) end() Formula {
	end := l.Formula
	end.ForAll, end.If = nil, nil
	return end
}

// plain tells whether l is said as every law was at first: of some case, with conditions and an
// end that compare two things.  Then nothing in it is said more than once.
func (l Law) plain() bool {
	return len(l.ForAll) > 0 && l.Equal != nil && !slices.ContainsFunc(l.If, func(c Formula) bool { return !c.atom() })
}

// sought are what l looks for in the world of its type, (NAME, TYPE): the names that it binds
// inside what it says, and names again.
func (l Law) sought() [][2]string {
	var sought [][2]string
	for _, f := range slices.Concat([]Formula{l.end()}, l.If) {
		for _, v := range f.binds() {
			if l.uses(v[0]) {
				sought = append(sought, v)
			}
		}
	}
	return sought
}

// worlds are the types in whose world l looks for something.
func (l Law) worlds() []string {
	var types []string
	for _, v := range l.sought() {
		if !slices.Contains(types, v[1]) {
			types = append(types, v[1])
		}
	}
	return types
}

// bound are the names that l binds, (NAME, TYPE): its cases, and what it looks for.
func (l Law) bound() [][2]string { return slices.Concat(l.ForAll, l.sought()) }

// atom tells whether f is that two things are the same, or that they are not.
func (f Formula) atom() bool { return f.Equal != nil || f.Different != nil }

// sides are the two things that f compares.
func (f Formula) sides() [2]Term {
	if f.Different != nil {
		return *f.Different
	}
	return *f.Equal
}

// inside are the formulas right inside f.
func (f Formula) inside() []Formula {
	inside := slices.Clone(f.If)
	for _, it := range []*Formula{f.Then, f.Not, f.Holds} {
		if it != nil {
			inside = append(inside, *it)
		}
	}
	return slices.Concat(inside, f.And, f.Or)
}

// atoms are the comparisons in f: itself, if it is one.
func (f Formula) atoms() []Formula {
	if f.atom() {
		return []Formula{f}
	}
	var atoms []Formula
	for _, it := range f.inside() {
		atoms = append(atoms, it.atoms()...)
	}
	return atoms
}

// binds are the names that f binds, (NAME, TYPE): its own, and those inside it.
func (f Formula) binds() [][2]string {
	binds := slices.Concat(f.ForAll, f.Exists)
	for _, it := range f.inside() {
		binds = append(binds, it.binds()...)
	}
	return binds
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

// fails says that f does not hold.
func (w writer) fails(f Formula) string {
	said, _ := w.holds(f, true)
	return said
}

// holds says that f holds, or, if not, that it does not; and whether what it says is more things
// joined, that want brackets inside another.  To say that something does not hold, each thing in
// it is turned into its contrary: of every one becomes there is one, and becomes or.
func (w writer) holds(f Formula, not bool) (string, bool) {
	// all of the parts, or one of them: each as it is, or its contrary.
	joined := func(all bool, parts []Formula, nots []bool) (string, bool) {
		said := make([]string, len(parts))
		for i, part := range parts {
			it, more := w.holds(part, nots[i])
			if more {
				it = "(" + it + ")"
			}
			said[i] = it
		}
		if all {
			return strings.Join(said, " && "), len(said) > 1
		}
		return strings.Join(said, " || "), len(said) > 1
	}
	same := func(parts []Formula, not bool) []bool { return slices.Repeat([]bool{not}, len(parts)) }
	// what is looked for in a world: of every one, or one.
	looked := func(every bool, names [][2]string, inside Formula) (string, bool) {
		said, more := w.holds(inside, not)
		word := "esiste"
		if every != not {
			word = "ogni"
		}
		for _, v := range slices.Backward(names) {
			if w.law.uses(v[0]) {
				said = fmt.Sprintf("%s(%s, func(%s %s) bool { return %s })", word, w.world(v[1]), variable(v[0]), goType(v[1]), said)
				more = false
			}
		}
		return said, more
	}
	switch {
	case f.atom():
		sides := f.sides()
		return w.compare(w.term(sides[0]), w.term(sides[1]), sides[0], sides[1], (f.Different != nil) != not), false
	case f.Not != nil:
		return w.holds(*f.Not, !not)
	case f.Then != nil:
		// If these then that: one of these does not hold, or that does.
		return joined(not, append(slices.Clone(f.If), *f.Then), append(same(f.If, !not), not))
	case f.Holds != nil && len(f.ForAll) > 0:
		return looked(true, f.ForAll, *f.Holds)
	case f.Holds != nil:
		return looked(false, f.Exists, *f.Holds)
	case len(f.And) > 0:
		return joined(!not, f.And, same(f.And, not))
	case len(f.Or) > 0:
		return joined(not, f.Or, same(f.Or, not))
	default:
		return fmt.Sprint(f.Sure != nil && *f.Sure != not), false
	}
}

// says is f as it reads, for who has to see what did not hold.
func (w writer) says(f Formula) string {
	each := func(parts []Formula, with string) string {
		said := make([]string, len(parts))
		for i, part := range parts {
			said[i] = w.says(part)
		}
		return strings.Join(said, with)
	}
	names := func(names [][2]string) string {
		said := make([]string, len(names))
		for i, v := range names {
			said[i] = variable(v[0])
		}
		return strings.Join(said, ", ")
	}
	switch {
	case f.Different != nil:
		return w.term(f.Different[0]) + " non è " + w.term(f.Different[1])
	case f.Equal != nil:
		return w.term(f.Equal[0]) + " è " + w.term(f.Equal[1])
	case f.Not != nil:
		return "non (" + w.says(*f.Not) + ")"
	case f.Then != nil:
		return "se " + each(f.If, " e ") + " allora " + w.says(*f.Then)
	case f.Holds != nil && len(f.ForAll) > 0:
		return "per ogni " + names(f.ForAll) + ", " + w.says(*f.Holds)
	case f.Holds != nil:
		return "esiste " + names(f.Exists) + " tale che " + w.says(*f.Holds)
	case len(f.And) > 0:
		return "(" + each(f.And, " e ") + ")"
	case len(f.Or) > 0:
		return "(" + each(f.Or, " o ") + ")"
	default:
		return fmt.Sprint(f.Sure != nil && *f.Sure)
	}
}

// world is the name of the world of the type t: all the values of that type that the law is
// tried with.
func (w writer) world(t string) string { return free(w.law, "mondo"+camel(t)) }

// members are those of the world of the type t: the cases of that type, and the values that the
// project lists.  Of what is true or false there are two, and nobody has to list them.
func (w writer) members(t string) string {
	if t == "Bool" {
		return "[]bool{false, true}"
	}
	var cases, lists []string
	for _, v := range w.law.ForAll {
		if v[1] == t && w.law.uses(v[0]) {
			cases = append(cases, variable(v[0]))
		}
	}
	for _, v := range w.law.sought() {
		if list := "f." + listOf(w.spec, v) + "()"; v[1] == t && !slices.Contains(lists, list) {
			lists = append(lists, list)
		}
	}
	if len(cases) == 0 && len(lists) == 1 {
		return lists[0]
	}
	return "slices.Concat(" + strings.Join(append([]string{"[]" + goType(t) + "{" + strings.Join(cases, ", ") + "}"}, lists...), ", ") + ")"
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
		for _, f := range slices.Concat([]Formula{l.end()}, l.If) {
			if slices.ContainsFunc(f.atoms(), func(a Formula) bool { return s.typeOf(l, a.sides()[0]) == t }) {
				return true
			}
		}
		return false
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
	for _, v := range l.bound() {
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

// lists are where the project lists the values among which a law looks for something, (NAME, TYPE).
func (s Spec) lists() [][2]string {
	var lists [][2]string
	for _, l := range s.Laws {
		for _, v := range l.sought() {
			if c := [2]string{listOf(s, v), v[1]}; v[1] != "Bool" && !slices.Contains(lists, c) {
				lists = append(lists, c)
			}
		}
	}
	return lists
}

// looks tells whether some law looks for something in a world.
func (s Spec) looks() bool {
	return slices.ContainsFunc(s.Laws, func(l Law) bool { return len(l.sought()) > 0 })
}

// listOf is where the project lists the values for v: one list for a type of the model, and one
// for each name of another type, as for the cases.
func listOf(s Spec, v [2]string) string {
	if slices.Contains(s.Types, v[1]) {
		return "Ogni" + camel(v[1])
	}
	return "Ogni" + camel(v[0])
}

func caseOf(s Spec, v [2]string) string {
	if slices.Contains(s.Types, v[1]) {
		return "Caso" + camel(v[1])
	}
	return "Caso" + camel(v[0])
}

// free is name, if l binds nothing with it already.
func free(l Law, name string) string {
	if slices.ContainsFunc(l.bound(), func(v [2]string) bool { return variable(v[0]) == name }) {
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
	if token.IsKeyword(word) || slices.Contains([]string{"t", "f", "rapid", "testing", "slices", "esiste", "ogni"}, word) {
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
