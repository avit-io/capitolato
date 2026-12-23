// Code generated from scorta.capitolato. DO NOT EDIT.

package leggi

import (
	"testing"

	"pgregory.net/rapid"
)

// Fornito lega le parole di scorta.capitolato al modello, e dal modello pesca i casi.
// Un'operazione può modificare ciò che riceve: dopo, le leggi non lo usano più.
type Fornito[Scorta any, Nome comparable] interface {
	Nuova() Scorta
	Metti(Scorta, Nome, int) Scorta
	Carica(Scorta, Nome, int) Scorta
	Togli(Scorta, Nome) Scorta
	Quanto(Scorta, Nome) int
	Presente(Scorta, Nome) bool

	CasoNome() *rapid.Generator[Nome]
	CasoScorta() *rapid.Generator[Scorta]
	CasoQuantità() *rapid.Generator[int]
	CasoPrima() *rapid.Generator[int]
	CasoDopo() *rapid.Generator[int]

	// Uguale a quello che riceve; cambiare l'uno non cambia l'altro.
	CopiaScorta(Scorta) Scorta
}

// Prova prova ogni legge di scorta.capitolato.
func Prova[Scorta any, Nome comparable](t *testing.T, f Fornito[Scorta, Nome]) {
	t.Run("una-nuova-è-vuota", func(t *testing.T) { provaUnaNuovaÈVuota(t, f) })
	t.Run("messo-si-ritrova", func(t *testing.T) { provaMessoSiRitrova(t, f) })
	t.Run("tolto-è-zero", func(t *testing.T) { provaToltoÈZero(t, f) })
	t.Run("mettere-lascia-gli-altri", func(t *testing.T) { provaMettereLasciaGliAltri(t, f) })
	t.Run("mettere-non-ne-porta-altri", func(t *testing.T) { provaMettereNonNePortaAltri(t, f) })
	t.Run("togliere-lascia-gli-altri", func(t *testing.T) { provaTogliereLasciaGliAltri(t, f) })
	t.Run("caricare-somma", func(t *testing.T) { provaCaricareSomma(t, f) })
	t.Run("l-ordine-non-conta", func(t *testing.T) { provaLOrdineNonConta(t, f) })
	t.Run("assente-è-zero", func(t *testing.T) { provaAssenteÈZero(t, f) })
	t.Run("messo-è-presente", func(t *testing.T) { provaMessoÈPresente(t, f) })
}

func provaUnaNuovaÈVuota[Scorta any, Nome comparable](t *testing.T, f Fornito[Scorta, Nome]) {
	rapid.Check(t, func(t *rapid.T) {
		nome := f.CasoNome().Draw(t, "nome")

		uno := f.Quanto(f.Nuova(), nome)
		if uno != 0 {
			t.Fatalf("f.Quanto(f.Nuova(), nome) è %v, e doveva essere 0", uno)
		}
	})
}

func provaMessoSiRitrova[Scorta any, Nome comparable](t *testing.T, f Fornito[Scorta, Nome]) {
	rapid.Check(t, func(t *rapid.T) {
		scorta := f.CasoScorta().Draw(t, "scorta")
		nome := f.CasoNome().Draw(t, "nome")
		quantità := f.CasoQuantità().Draw(t, "quantità")

		dopo := f.Quanto(f.Metti(scorta, nome, quantità), nome)
		if dopo != quantità {
			t.Fatalf("quantità è %v, f.Quanto(f.Metti(scorta, nome, quantità), nome) è %v", quantità, dopo)
		}
	})
}

func provaToltoÈZero[Scorta any, Nome comparable](t *testing.T, f Fornito[Scorta, Nome]) {
	rapid.Check(t, func(t *rapid.T) {
		scorta := f.CasoScorta().Draw(t, "scorta")
		nome := f.CasoNome().Draw(t, "nome")
		if !f.Presente(scorta, nome) {
			t.Skip("la legge non ne parla")
		}

		dopo := f.Quanto(f.Togli(scorta, nome), nome)
		if dopo != 0 {
			t.Fatalf("f.Quanto(f.Togli(scorta, nome), nome) è %v, e doveva essere 0", dopo)
		}
	})
}

func provaMettereLasciaGliAltri[Scorta any, Nome comparable](t *testing.T, f Fornito[Scorta, Nome]) {
	rapid.Check(t, func(t *rapid.T) {
		scorta := f.CasoScorta().Draw(t, "scorta")
		nome := f.CasoNome().Draw(t, "nome")
		altro := f.CasoNome().Draw(t, "altro")
		quantità := f.CasoQuantità().Draw(t, "quantità")
		if nome == altro {
			t.Skip("la legge non ne parla")
		}
		if !f.Presente(scorta, altro) {
			t.Skip("la legge non ne parla")
		}

		prima := f.Quanto(scorta, altro)
		dopo := f.Quanto(f.Metti(scorta, nome, quantità), altro)
		if dopo != prima {
			t.Fatalf("f.Quanto(scorta, altro) è %v, f.Quanto(f.Metti(scorta, nome, quantità), altro) è %v", prima, dopo)
		}
	})
}

func provaMettereNonNePortaAltri[Scorta any, Nome comparable](t *testing.T, f Fornito[Scorta, Nome]) {
	rapid.Check(t, func(t *rapid.T) {
		scorta := f.CasoScorta().Draw(t, "scorta")
		nome := f.CasoNome().Draw(t, "nome")
		altro := f.CasoNome().Draw(t, "altro")
		quantità := f.CasoQuantità().Draw(t, "quantità")
		if nome == altro {
			t.Skip("la legge non ne parla")
		}
		if f.Presente(scorta, altro) {
			t.Skip("la legge non ne parla")
		}

		dopo := f.Presente(f.Metti(scorta, nome, quantità), altro)
		if dopo {
			t.Fatalf("f.Presente(f.Metti(scorta, nome, quantità), altro) è %v, e doveva essere false", dopo)
		}
	})
}

func provaTogliereLasciaGliAltri[Scorta any, Nome comparable](t *testing.T, f Fornito[Scorta, Nome]) {
	rapid.Check(t, func(t *rapid.T) {
		scorta := f.CasoScorta().Draw(t, "scorta")
		nome := f.CasoNome().Draw(t, "nome")
		altro := f.CasoNome().Draw(t, "altro")
		if nome == altro {
			t.Skip("la legge non ne parla")
		}
		if !f.Presente(scorta, altro) {
			t.Skip("la legge non ne parla")
		}

		prima := f.Quanto(scorta, altro)
		dopo := f.Quanto(f.Togli(scorta, nome), altro)
		if dopo != prima {
			t.Fatalf("f.Quanto(scorta, altro) è %v, f.Quanto(f.Togli(scorta, nome), altro) è %v", prima, dopo)
		}
	})
}

func provaCaricareSomma[Scorta any, Nome comparable](t *testing.T, f Fornito[Scorta, Nome]) {
	rapid.Check(t, func(t *rapid.T) {
		scorta := f.CasoScorta().Draw(t, "scorta")
		nome := f.CasoNome().Draw(t, "nome")
		quantità := f.CasoQuantità().Draw(t, "quantità")

		prima := f.Quanto(scorta, nome) + quantità
		dopo := f.Quanto(f.Carica(scorta, nome, quantità), nome)
		if dopo != prima {
			t.Fatalf("f.Quanto(scorta, nome) + quantità è %v, f.Quanto(f.Carica(scorta, nome, quantità), nome) è %v", prima, dopo)
		}
	})
}

func provaLOrdineNonConta[Scorta any, Nome comparable](t *testing.T, f Fornito[Scorta, Nome]) {
	rapid.Check(t, func(t *rapid.T) {
		scorta := f.CasoScorta().Draw(t, "scorta")
		nome := f.CasoNome().Draw(t, "nome")
		altro := f.CasoNome().Draw(t, "altro")
		prima := f.CasoPrima().Draw(t, "prima")
		dopo := f.CasoDopo().Draw(t, "dopo")
		if nome == altro {
			t.Skip("la legge non ne parla")
		}

		uno := f.Quanto(f.Metti(f.Metti(f.CopiaScorta(scorta), nome, prima), altro, dopo), nome)
		altroValore := f.Quanto(f.Metti(f.Metti(f.CopiaScorta(scorta), altro, dopo), nome, prima), nome)
		if altroValore != uno {
			t.Fatalf("f.Quanto(f.Metti(f.Metti(f.CopiaScorta(scorta), nome, prima), altro, dopo), nome) è %v, f.Quanto(f.Metti(f.Metti(f.CopiaScorta(scorta), altro, dopo), nome, prima), nome) è %v", uno, altroValore)
		}
	})
}

func provaAssenteÈZero[Scorta any, Nome comparable](t *testing.T, f Fornito[Scorta, Nome]) {
	rapid.Check(t, func(t *rapid.T) {
		scorta := f.CasoScorta().Draw(t, "scorta")
		nome := f.CasoNome().Draw(t, "nome")
		if f.Presente(scorta, nome) {
			t.Skip("la legge non ne parla")
		}

		uno := f.Quanto(scorta, nome)
		if uno != 0 {
			t.Fatalf("f.Quanto(scorta, nome) è %v, e doveva essere 0", uno)
		}
	})
}

func provaMessoÈPresente[Scorta any, Nome comparable](t *testing.T, f Fornito[Scorta, Nome]) {
	rapid.Check(t, func(t *rapid.T) {
		scorta := f.CasoScorta().Draw(t, "scorta")
		nome := f.CasoNome().Draw(t, "nome")
		quantità := f.CasoQuantità().Draw(t, "quantità")
		if quantità == 0 {
			t.Skip("la legge non ne parla")
		}

		dopo := f.Presente(f.Metti(scorta, nome, quantità), nome)
		if !dopo {
			t.Fatalf("f.Presente(f.Metti(scorta, nome, quantità), nome) è %v, e doveva essere true", dopo)
		}
	})
}
