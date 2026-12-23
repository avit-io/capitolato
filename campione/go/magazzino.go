// Package magazzino is the model: what is in a warehouse is what went in and out.
package magazzino

type Codice struct{ Reparto, Numero int }

type Movimento struct {
	Cosa  Codice
	Pezzi int
}

type Magazzino struct{ registro []Movimento }

func (m *Magazzino) Registra(v Movimento) { m.registro = append(m.registro, v) }

func (m *Magazzino) Giacenza(c Codice) int {
	pezzi := 0
	for _, v := range m.registro {
		if v.Cosa == c {
			pezzi += v.Pezzi
		}
	}
	return pezzi
}
