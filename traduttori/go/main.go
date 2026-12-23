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
// What a law says that there is, the project gives, from what the law has already.  Nobody looks
// for it: the test asks for it, and tries it.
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
	Name  string `json:"op"`
	Takes []Type `json:"prende"`
	Gives Type   `json:"dà"`
}

// Law is one thing to try: Part says which, if its claim says more than one.
type Law struct {
	Name   string    `json:"legge"`
	Part   int       `json:"parte"`
	ForAll []Binder  `json:"per-ogni"`
	If     []Formula `json:"se"`
	Given  []Given   `json:"dati"`
	Formula
}

// Given is what the project gives, From other names, after so many conditions.  It is what the law
// says that there is; or, if Against, one of which it is not true what the law supposes of every one.
type Given struct {
	Name    string   `json:"dato"`
	Type    Type     `json:"tipo"`
	Against bool     `json:"smentisce"`
	From    []string `json:"da"`
	After   int      `json:"dopo"`
}

// Formula is one of these.
type Formula struct {
	Equal     *[2]Term  `json:"uguali"`
	Different *[2]Term  `json:"diversi"`
	Not       *Formula  `json:"non"`
	When      []Formula `json:"se"`
	Then      *Formula  `json:"allora"`
	And       []Formula `json:"e"`
	Or        []Formula `json:"o"`
	Sure      *bool     `json:"vero"`
}

// Term is a name, a value (a number or a boolean), a list that is written, or an operation of terms.
type Term struct {
	Name  string `json:"nome"`
	Value any    `json:"valore"`
	List  []Term `json:"lista"`
	Op    string `json:"op"`
	Of    []Term `json:"di"`
}

// Type is a name of the specification, with [] before it if it is a list of them.
type Type string

// UnmarshalJSON reads "TYPE", or {"lista": TYPE}.
func (t *Type) UnmarshalJSON(text []byte) error {
	var list struct {
		Of Type `json:"lista"`
	}
	if err := json.Unmarshal(text, &list); err == nil {
		*t = "[]" + list.Of
		return nil
	}
	var name string
	err := json.Unmarshal(text, &name)
	*t = Type(name)
	return err
}

// item is the type of what is in a list, if t is one.
func (t Type) item() (Type, bool) {
	inside, list := strings.CutPrefix(string(t), "[]")
	return Type(inside), list
}

// inmost is the type that is no list, inside t.
func (t Type) inmost() Type { return Type(strings.ReplaceAll(string(t), "[]", "")) }

// Binder is a name that a law binds, with its type.
type Binder struct {
	Name string
	Type Type
}

// UnmarshalJSON reads ["NAME", TYPE].
func (b *Binder) UnmarshalJSON(text []byte) error {
	return json.Unmarshal(text, &[2]any{&b.Name, &b.Type})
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
		p("%s() *rapid.Generator[%s]", c.Name, goType(c.Type))
	}
	given := map[string]bool{}
	for _, l := range s.Laws {
		for _, g := range l.Given {
			if given[l.gives(g)] {
				continue
			}
			if len(given) == 0 {
				p("\n// Ciò che una legge dice che c'è, lo dà il progetto. Il test non lo cerca: lo prova.")
				p("// Da qui non si cambia ciò che si riceve, e non lo si dà indietro: semmai una copia.")
			}
			given[l.gives(g)] = true
			from := make([]string, len(g.From))
			for i, name := range g.From {
				from[i] = variable(name) + " " + goType(s.typeOf(l, Term{Name: name}))
			}
			p("\n// %s", l.asks(g))
			p("%s(%s) %s", l.gives(g), strings.Join(from, ", "), goType(g.Type))
		}
	}
	for i, t := range s.copied() {
		if i == 0 {
			p("\n// Uguale a quello che riceve; cambiare l'uno non cambia l'altro.")
		}
		p("Copia%s(%s) %s", camel(string(t)), t, t)
	}
	for _, t := range s.Types {
		if s.made(Type(t)) && s.compared(Type(t)) {
			p("\n// Se due valori sono uguali per chi li usa, anche se non sono lo stesso.")
			p("Uguali%s(%s, %s) bool", camel(t), t, t)
		}
	}
	p("}\n")

	p("// Prova prova ogni legge di %s.", s.Name)
	p("func Prova%s(t *testing.T, f Fornito%s) {", s.params(), brackets(s.Types))
	for _, l := range s.Laws {
		p("t.Run(%q, func(t *testing.T) { prova%s(t, f) })", l.title(), camel(l.title()))
	}
	p("}")

	for _, l := range s.Laws {
		s.writeLaw(p, l)
	}
	imports := "\"testing\"\n\n\"pgregory.net/rapid\""
	if strings.Contains(b.String(), "slices.") {
		imports = "\"slices\"\n" + imports
	}
	head := fmt.Sprintf("// Code generated from %s. DO NOT EDIT.\n\npackage %s\n\nimport (\n%s\n)\n\n", s.Name, pkg, imports)
	return format.Source(append([]byte(head), b.Bytes()...))
}

func (s Spec) writeLaw(p printer, l Law) {
	w := writer{s, l, s.changedTwice(l), true}

	p("\nfunc prova%s%s(t *testing.T, f Fornito%s) {", camel(l.title()), s.params(), brackets(s.Types))
	p("rapid.Check(t, func(t *rapid.T) {")
	for _, v := range l.ForAll {
		if l.uses(v.Name) {
			p("%s := f.%s().Draw(t, %q)", variable(v.Name), caseOf(s, v), v.Name)
		}
	}
	speaks := func(conditions []Formula) {
		for _, c := range conditions {
			p("if %s {\nt.Skip(\"la legge non ne parla\")\n}", w.fails(c))
		}
	}
	tried := 0
	for _, g := range l.Given {
		speaks(l.If[tried:g.After])
		tried = g.After
		from := make([]string, len(g.From))
		for i, name := range g.From {
			from[i] = variable(name)
		}
		p("%s := f.%s(%s)", variable(g.Name), l.gives(g), strings.Join(from, ", "))
		p("t.Logf(%s, %s)", quote(g.Name+", che dà il progetto: %v"), variable(g.Name))
	}
	speaks(l.If[tried:])
	p("")

	if !l.atom() {
		p("if %s {", w.fails(l.Formula))
		p("t.Fatal(%s)", quote("non vale: "+w.says(l.Formula)))
		p("}\n})\n}")
		return
	}
	first, then := l.sides()[0], l.sides()[1]
	if s.changes(first) && !s.changes(then) {
		first, then = then, first
	}

	// What is not a name or a value gets a name, that says when it is read.
	names := [2]string{"uno", "altro"}
	if s.changes(then) && !s.changes(first) {
		names = [2]string{"prima", "dopo"}
	}
	var said, args []string
	sides := w.both([2]Term{first, then})
	for i, side := range [2]Term{first, then} {
		switch {
		case side.empty() && l.Different != nil:
			said = append(said, "e doveva avere qualcosa")
		case side.empty():
			said = append(said, "e doveva essere vuota")
		case side.Op != "" || side.List != nil:
			name := free(l, names[i])
			p("%s := %s", name, sides[i])
			said, args = append(said, sides[i]+" è %v"), append(args, name)
			sides[i] = name
		case side.Name != "":
			said, args = append(said, sides[i]+" è %v"), append(args, sides[i])
		case l.Different != nil:
			said = append(said, "e non doveva essere "+sides[i])
		default:
			said = append(said, "e doveva essere "+sides[i])
		}
	}
	if first.Value != nil || first.empty() {
		slices.Reverse(said)
	}
	if l.Different != nil && len(args) == 2 {
		said = append(said, "e non dovevano essere uguali")
	}
	p("if %s {", w.compare(sides[1], sides[0], then, first, l.Different == nil))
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
	for _, inner := range t.List {
		names = append(names, s.changed(inner)...)
	}
	for i, inner := range t.Of {
		if known && inner.Name != "" && op.Takes[i] == op.Gives && s.model(op.Gives) {
			names = append(names, inner.Name)
		}
		names = append(names, s.changed(inner)...)
	}
	return names
}

func (s Spec) changes(t Term) bool { return len(s.changed(t)) > 0 }

// changedTwice are the names that l gives away, and needs again: more than once at its end, or in
// what does not end it, for something else comes after.
func (s Spec) changedTwice(l Law) []string {
	var all, twice []string
	for _, f := range l.If {
		for _, t := range f.terms() {
			twice = append(twice, s.changed(t)...)
		}
	}
	for _, t := range l.Formula.terms() {
		for _, name := range s.changed(t) {
			if slices.Contains(all, name) || !l.atom() {
				twice = append(twice, name)
			}
			all = append(all, name)
		}
	}
	return twice
}

// copied are the types of which some law needs a copy.
func (s Spec) copied() []Type {
	var types []Type
	for _, l := range s.Laws {
		for _, name := range s.changedTwice(l) {
			if t := s.typeOf(l, Term{Name: name}); !slices.Contains(types, t) {
				types = append(types, t)
			}
		}
	}
	return types
}

// title is the name of l, with its part.
func (l Law) title() string {
	if l.Part > 0 {
		return fmt.Sprintf("%s/%d", l.Name, l.Part)
	}
	return l.Name
}

// gives is what the project gives g with: the same for every part of a law.
func (l Law) gives(g Given) string { return camel(g.Name) + camel(l.Name) }

// asks says what g is, to who has to give it.
func (l Law) asks(g Given) string {
	if g.Against {
		return fmt.Sprintf("«%s» suppone qualcosa di ogni %s: qui, uno di cui non è vero, se c'è.", l.Name, g.Name)
	}
	return fmt.Sprintf("«%s» dice che c'è: %s.", l.Name, g.Name)
}

func (l Law) terms() []Term {
	terms := l.Formula.terms()
	for _, c := range l.If {
		terms = append(terms, c.terms()...)
	}
	return terms
}

// uses tells whether l names again a case: in what it says, or to have something given.
func (l Law) uses(name string) bool {
	return l.times(name) > 0
}

// times is how many times l names name: in what it says, or to have something given.
func (l Law) times(name string) int {
	times := 0
	for _, t := range l.terms() {
		times += t.times(name)
	}
	for _, g := range l.Given {
		if slices.Contains(g.From, name) {
			times++
		}
	}
	return times
}

// bound are the names of l: its cases, and what is given.
func (l Law) bound() []Binder {
	bound := slices.Clone(l.ForAll)
	for _, g := range l.Given {
		bound = append(bound, Binder{g.Name, g.Type})
	}
	return bound
}

// atom tells whether f is that two things are the same, or that they are not.
func (f Formula) atom() bool { return f.Equal != nil || f.Different != nil }

// sides are the two things that f, an atom, compares.
func (f Formula) sides() [2]Term {
	if f.Different != nil {
		return *f.Different
	}
	return *f.Equal
}

// atoms are the comparisons in f.
func (f Formula) atoms() []Formula {
	if f.atom() {
		return []Formula{f}
	}
	inside := slices.Concat(f.When, f.And, f.Or)
	for _, it := range []*Formula{f.Then, f.Not} {
		if it != nil {
			inside = append(inside, *it)
		}
	}
	var atoms []Formula
	for _, it := range inside {
		atoms = append(atoms, it.atoms()...)
	}
	return atoms
}

// terms are those that f compares.
func (f Formula) terms() []Term {
	var terms []Term
	for _, a := range f.atoms() {
		sides := a.sides()
		terms = append(terms, sides[0], sides[1])
	}
	return terms
}

// times is how many times t names name.
func (t Term) times(name string) int {
	times := 0
	if t.Name == name {
		times = 1
	}
	for _, inner := range slices.Concat(t.List, t.Of) {
		times += inner.times(name)
	}
	return times
}

// empty tells whether t is the list with nothing, that is written.
func (t Term) empty() bool { return t.List != nil && len(t.List) == 0 }

// writer writes the terms of a law.
type writer struct {
	spec  Spec
	law   Law
	twice []string
	// copies tells whether to write that something is a copy: who reads does not need it.
	copies bool
}

// term is t, that has to be of the type want: it is asked only for a list with nothing in it.
func (w writer) term(t Term, want Type) string {
	switch {
	case t.Value != nil:
		return fmt.Sprint(t.Value)
	case t.List != nil:
		if want == "" {
			want = w.spec.typeOf(w.law, t)
		}
		item, _ := want.item()
		return goType(want) + "{" + w.terms(t.List, slices.Repeat([]Type{item}, len(t.List))) + "}"
	case t.Op == "+":
		return w.term(t.Of[0], "Nat") + " + " + w.term(t.Of[1], "Nat")
	case t.Op == "++":
		if want == "" {
			want = w.spec.typeOf(w.law, t)
		}
		return "slices.Concat(" + w.terms(t.Of, []Type{want, want}) + ")"
	case t.Op == "length":
		return "len(" + w.term(t.Of[0], "") + ")"
	case t.Op != "":
		op, _ := w.spec.op(t.Op)
		of := make([]string, len(t.Of))
		for i, inner := range t.Of {
			of[i] = w.term(inner, op.Takes[i])
			if inner.Name != "" && op.Takes[i] == op.Gives && slices.Contains(w.twice, inner.Name) {
				of[i] = fmt.Sprintf("f.Copia%s(%s)", camel(string(op.Gives)), of[i])
			}
			// An operation can change a list that it is given, even if it gives something else.
			if _, list := op.Takes[i].item(); list && inner.Name != "" && w.copies && w.law.times(inner.Name) > 1 {
				of[i] = "slices.Clone(" + of[i] + ")"
			}
		}
		return fmt.Sprintf("f.%s(%s)", camel(t.Op), strings.Join(of, ", "))
	default:
		return variable(t.Name)
	}
}

// terms are more of them, each with its type.
func (w writer) terms(terms []Term, types []Type) string {
	said := make([]string, len(terms))
	for i, t := range terms {
		said[i] = w.term(t, types[i])
	}
	return strings.Join(said, ", ")
}

// both are the two sides of an atom, that have one type.
func (w writer) both(sides [2]Term) [2]string {
	t := w.spec.typeOfBoth(w.law, sides)
	return [2]string{w.term(sides[0], t), w.term(sides[1], t)}
}

// fails says that f does not hold.
func (w writer) fails(f Formula) string {
	said, _ := w.holds(f, true)
	return said
}

// holds says that f holds, or, if not, that it does not; and whether what it says is more things
// joined, that want brackets inside another.  To say that something does not hold, each thing in
// it is turned into its contrary, and « and » into « or ».
func (w writer) holds(f Formula, not bool) (string, bool) {
	// All the parts, or one: those in nots turned into their contrary.
	joined := func(all bool, nots, parts []Formula) (string, bool) {
		var said []string
		for i, part := range slices.Concat(nots, parts) {
			it, more := w.holds(part, not != (i < len(nots)))
			if more {
				it = "(" + it + ")"
			}
			said = append(said, it)
		}
		with := " || "
		if all != not {
			with = " && "
		}
		return strings.Join(said, with), len(said) > 1
	}
	switch {
	case f.atom():
		sides := f.sides()
		said := w.both(sides)
		return w.compare(said[0], said[1], sides[0], sides[1], (f.Different != nil) != not), false
	case f.Not != nil:
		return w.holds(*f.Not, !not)
	case f.Then != nil:
		// If these then that: one of these does not hold, or that does.
		return joined(false, f.When, []Formula{*f.Then})
	case len(f.And) > 0:
		return joined(true, nil, f.And)
	case len(f.Or) > 0:
		return joined(false, nil, f.Or)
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
	switch {
	case f.atom():
		is := " è "
		if f.Different != nil {
			is = " non è "
		}
		sides := f.sides()
		said := writer{w.spec, w.law, nil, false}.both(sides)
		return said[0] + is + said[1]
	case f.Not != nil:
		return "non (" + w.says(*f.Not) + ")"
	case f.Then != nil:
		return "(se " + each(f.When, " e ") + " allora " + w.says(*f.Then) + ")"
	case len(f.And) > 0:
		return "(" + each(f.And, " e ") + ")"
	case len(f.Or) > 0:
		return "(" + each(f.Or, " o ") + ")"
	default:
		return fmt.Sprint(f.Sure != nil && *f.Sure)
	}
}

// compare says that a and b, written from x and y, are the same, or that they are not.
func (w writer) compare(a, b string, x, y Term, not bool) string {
	t := w.spec.typeOfBoth(w.law, [2]Term{x, y})
	is := "=="
	if not {
		is = "!="
	}
	if x.empty() {
		a, y = b, x
	}
	if y.empty() {
		return "len(" + a + ") " + is + " 0"
	}
	if _, list := t.item(); list || w.spec.made(t) {
		if not {
			return "!" + w.same(t, a, b)
		}
		return w.same(t, a, b)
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
	return a + " " + is + " " + b
}

// same says that a and b, of the type t, are the same.
func (w writer) same(t Type, a, b string) string {
	item, list := t.item()
	_, nested := item.item()
	switch {
	case list && nested:
		return fmt.Sprintf("slices.EqualFunc(%s, %s, func(a, b %s) bool { return %s })", a, b, goType(item), w.same(item, "a", "b"))
	case list && w.spec.made(item):
		return fmt.Sprintf("slices.EqualFunc(%s, %s, f.Uguali%s)", a, b, camel(string(item)))
	case list:
		return fmt.Sprintf("slices.Equal(%s, %s)", a, b)
	case w.spec.made(t):
		return fmt.Sprintf("f.Uguali%s(%s, %s)", camel(string(t)), a, b)
	default:
		return a + " == " + b
	}
}

// model tells whether t is a type of the model.
func (s Spec) model(t Type) bool { return slices.Contains(s.Types, string(t)) }

// made tells whether t is a type of the model that some operation makes.  One that lists some of
// them does not.
func (s Spec) made(t Type) bool {
	return s.model(t) && slices.ContainsFunc(s.Ops, func(op Op) bool { return op.Gives == t })
}

// compared tells whether some law compares two values of the type t, or two lists of them.
func (s Spec) compared(t Type) bool {
	return slices.ContainsFunc(s.Laws, func(l Law) bool {
		for _, f := range append(slices.Clone(l.If), l.Formula) {
			if slices.ContainsFunc(f.atoms(), func(a Formula) bool {
				sides := a.sides()
				return !sides[0].empty() && !sides[1].empty() && s.typeOfBoth(l, sides).inmost() == t
			}) {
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
		if s.compared(Type(t)) && !s.made(Type(t)) {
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

// typeOf is the type of t in l; of a list with nothing in it, that is written, it is not known.
func (s Spec) typeOf(l Law, t Term) Type {
	switch {
	case t.List != nil:
		for _, inner := range t.List {
			if of := s.typeOf(l, inner); of != "" {
				return "[]" + of
			}
		}
		return ""
	case t.Op == "++":
		return s.typeOfBoth(l, [2]Term{t.Of[0], t.Of[1]})
	case t.Op == "+", t.Op == "length":
		return "Nat"
	case t.Op != "":
		op, _ := s.op(t.Op)
		return op.Gives
	case t.Name != "":
		for _, v := range l.bound() {
			if v.Name == t.Name {
				return v.Type
			}
		}
	}
	if _, is := t.Value.(bool); is {
		return "Bool"
	}
	return "Nat"
}

// typeOfBoth is the type of two terms that have the same: one of them may not say it.
func (s Spec) typeOfBoth(l Law, both [2]Term) Type {
	if t := s.typeOf(l, both[0]); t != "" {
		return t
	}
	return s.typeOf(l, both[1])
}

// cases are what the project draws, one for a type of the model, and one for each
// name of another type, for a number says nothing of what it counts.
func (s Spec) cases() []Binder {
	var cases []Binder
	for _, l := range s.Laws {
		for _, v := range l.ForAll {
			if c := (Binder{caseOf(s, v), v.Type}); l.uses(v.Name) && !slices.Contains(cases, c) {
				cases = append(cases, c)
			}
		}
	}
	return cases
}

func caseOf(s Spec, v Binder) string {
	if s.model(v.Type) {
		return "Caso" + camel(string(v.Type))
	}
	return "Caso" + camel(v.Name)
}

// free is name, if nothing in l has it already.
func free(l Law, name string) string {
	if slices.ContainsFunc(l.bound(), func(v Binder) bool { return variable(v.Name) == name }) {
		return free(l, name+"Valore")
	}
	return name
}

func goType(t Type) string {
	if item, list := t.item(); list {
		return "[]" + goType(item)
	}
	switch t {
	case "Nat":
		return "int"
	case "Bool":
		return "bool"
	}
	return string(t)
}

// variable is a name of a law as one of Go, that is not a word of Go, nor one used here.
func variable(name string) string {
	runes := []rune(camel(name))
	runes[0] = unicode.ToLower(runes[0])
	word := string(runes)
	if token.IsKeyword(word) || slices.Contains([]string{"t", "f", "rapid", "testing", "slices", "len"}, word) {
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
