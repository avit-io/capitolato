package magazzino

import (
	"os"
	"slices"
	"testing"

	"magazzino/leggi"
	"pgregory.net/rapid"
)

// nostro dice che cosa vogliono dire, qui, le parole di scorta.capitolato.
type nostro struct{}

func (nostro) Nuova() *Magazzino { return &Magazzino{} }

func (nostro) Quanto(m *Magazzino, c Codice) int { return m.Giacenza(c) }

func (nostro) Presente(m *Magazzino, c Codice) bool { return m.Giacenza(c) > 0 }

func (n nostro) Vuota(m *Magazzino) bool { return len(n.nomi(m)) == 0 }

func (nostro) Carica(m *Magazzino, c Codice, q int) *Magazzino {
	m.Registra(Movimento{Cosa: c, Pezzi: q})
	return m
}

func (n nostro) Metti(m *Magazzino, c Codice, q int) *Magazzino {
	return n.Carica(m, c, q-m.Giacenza(c))
}

func (n nostro) Togli(m *Magazzino, c Codice) *Magazzino { return n.Metti(m, c, 0) }

func (nostro) CopiaScorta(m *Magazzino) *Magazzino {
	return &Magazzino{registro: slices.Clone(m.registro)}
}

// nomi sono quelli che ci sono, nell'ordine in cui sono stati registrati.
func (n nostro) nomi(m *Magazzino) []Codice {
	var nomi []Codice
	for _, movimento := range m.registro {
		if c := movimento.Cosa; n.Presente(m, c) && !slices.Contains(nomi, c) {
			nomi = append(nomi, c)
		}
	}
	return nomi
}

// Da qui, ciò che le leggi dicono che c'è.

func (n nostro) NomeSeNonÈVuotaQualcosaCÈ(m *Magazzino) Codice { return n.nomi(m)[0] }

func (n nostro) NomeSeNienteCÈÈVuota(m *Magazzino) Codice {
	if nomi := n.nomi(m); len(nomi) > 0 {
		return nomi[0]
	}
	return Codice{Reparto: 1, Numero: 1}
}

func (n nostro) ScortaUnaConDueCose() *Magazzino {
	return n.Carica(n.Carica(n.Nuova(), Codice{Reparto: 1, Numero: 1}, 3), Codice{Reparto: 2, Numero: 1}, 5)
}

func (n nostro) NomeUnaConDueCose(m *Magazzino) Codice { return n.nomi(m)[0] }

func (n nostro) AltroUnaConDueCose(m *Magazzino, _ Codice) Codice { return n.nomi(m)[1] }

func (nostro) CasoNome() *rapid.Generator[Codice] {
	return rapid.Custom(func(t *rapid.T) Codice {
		return Codice{Reparto: rapid.IntRange(1, 2).Draw(t, "reparto"), Numero: rapid.IntRange(1, 2).Draw(t, "numero")}
	})
}

func (nostro) CasoQuantità() *rapid.Generator[int] { return rapid.IntRange(0, 100) }
func (nostro) CasoPrima() *rapid.Generator[int]    { return rapid.IntRange(0, 100) }
func (nostro) CasoDopo() *rapid.Generator[int]     { return rapid.IntRange(0, 100) }

func (n nostro) CasoScorta() *rapid.Generator[*Magazzino] {
	return rapid.Custom(func(t *rapid.T) *Magazzino {
		m := n.Nuova()
		for range rapid.IntRange(0, 6).Draw(t, "movimenti") {
			n.Metti(m, n.CasoNome().Draw(t, "nome"), n.CasoQuantità().Draw(t, "quantità"))
		}
		return m
	})
}

// Ciò che segue è rotto apposta, un modo alla volta: se il test passa lo stesso, è il
// traduttore a non andare. Lo sceglie la variabile ROTTO.

type dimentica struct{ nostro }

func (n dimentica) Metti(m *Magazzino, c Codice, q int) *Magazzino {
	return n.nostro.Metti(n.Nuova(), c, q)
}

type nonToglie struct{ nostro }

func (nonToglie) Togli(m *Magazzino, c Codice) *Magazzino { return m }

type toglieTutto struct{ nostro }

func (n toglieTutto) Togli(*Magazzino, Codice) *Magazzino { return n.Nuova() }

type sostituisce struct{ nostro }

func (n sostituisce) Carica(m *Magazzino, c Codice, q int) *Magazzino { return n.Metti(m, c, q) }

type mai struct{ nostro }

func (mai) Presente(*Magazzino, Codice) bool { return false }

type sempre struct{ nostro }

func (sempre) Presente(*Magazzino, Codice) bool { return true }

type maiVuota struct{ nostro }

func (maiVuota) Vuota(*Magazzino) bool { return false }

// Qui il programma è giusto, ed è rotto ciò che gli sta intorno.

type nomeSbagliato struct{ nostro }

func (nomeSbagliato) NomeSeNonÈVuotaQualcosaCÈ(*Magazzino) Codice {
	return Codice{Reparto: 9, Numero: 9}
}

type casiPoveri struct{ nostro }

func (n casiPoveri) CasoScorta() *rapid.Generator[*Magazzino] {
	return rapid.Custom(func(*rapid.T) *Magazzino { return n.Nuova() })
}

func TestScorta(t *testing.T) {
	switch os.Getenv("ROTTO") {
	case "":
		leggi.Prova(t, nostro{})
	case "dimentica":
		leggi.Prova(t, dimentica{})
	case "non-toglie":
		leggi.Prova(t, nonToglie{})
	case "toglie-tutto":
		leggi.Prova(t, toglieTutto{})
	case "sostituisce":
		leggi.Prova(t, sostituisce{})
	case "mai":
		leggi.Prova(t, mai{})
	case "sempre":
		leggi.Prova(t, sempre{})
	case "mai-vuota":
		leggi.Prova(t, maiVuota{})
	case "nome-sbagliato":
		leggi.Prova(t, nomeSbagliato{})
	case "casi-poveri":
		leggi.Prova(t, casiPoveri{})
	}
}
