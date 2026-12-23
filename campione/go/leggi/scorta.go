// Code generated from scorta.capitolato. DO NOT EDIT.

package leggi

import (
	"slices"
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

	// Fra quali valori si cerca, dove una legge dice che ce n'è uno, o lo dice di ognuno.
	// Chi fa il modello sa quali sono: più ne elenca, più il test dice.
	OgniNome() []Nome
	OgniScorta() []Scorta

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
	t.Run("dopo-aver-messo-qualcosa-c-è", func(t *testing.T) { provaDopoAverMessoQualcosaCÈ(t, f) })
	t.Run("non-sono-tutte-vuote", func(t *testing.T) { provaNonSonoTutteVuote(t, f) })
	t.Run("in-una-nuova-non-c-è-niente", func(t *testing.T) { provaInUnaNuovaNonCÈNiente(t, f) })
	t.Run("una-scorta-vuota-c-è", func(t *testing.T) { provaUnaScortaVuotaCÈ(t, f) })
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

func provaDopoAverMessoQualcosaCÈ[Scorta any, Nome comparable](t *testing.T, f Fornito[Scorta, Nome]) {
	rapid.Check(t, func(t *rapid.T) {
		scorta := f.CasoScorta().Draw(t, "scorta")
		nome := f.CasoNome().Draw(t, "nome")
		quantità := f.CasoQuantità().Draw(t, "quantità")
		mondoNome := slices.Concat([]Nome{nome}, f.OgniNome())
		if quantità == 0 {
			t.Skip("la legge non ne parla")
		}

		if ogni(mondoNome, func(uno Nome) bool { return !f.Presente(f.Metti(f.CopiaScorta(scorta), nome, quantità), uno) }) {
			t.Fatal("non vale: esiste uno tale che f.Presente(f.Metti(scorta, nome, quantità), uno) è true")
		}
	})
}

func provaNonSonoTutteVuote[Scorta any, Nome comparable](t *testing.T, f Fornito[Scorta, Nome]) {
	rapid.Check(t, func(t *rapid.T) {
		mondoScorta := f.OgniScorta()
		mondoNome := f.OgniNome()

		if ogni(mondoScorta, func(una Scorta) bool { return ogni(mondoNome, func(uno Nome) bool { return !f.Presente(una, uno) }) }) {
			t.Fatal("non vale: esiste una tale che esiste uno tale che f.Presente(una, uno) è true")
		}
	})
}

func provaInUnaNuovaNonCÈNiente[Scorta any, Nome comparable](t *testing.T, f Fornito[Scorta, Nome]) {
	rapid.Check(t, func(t *rapid.T) {
		nome := f.CasoNome().Draw(t, "nome")

		uno := f.Presente(f.Nuova(), nome)
		if uno {
			t.Fatalf("f.Presente(f.Nuova(), nome) è %v, e non doveva essere true", uno)
		}
	})
}

func provaUnaScortaVuotaCÈ[Scorta any, Nome comparable](t *testing.T, f Fornito[Scorta, Nome]) {
	rapid.Check(t, func(t *rapid.T) {
		mondoScorta := f.OgniScorta()
		mondoNome := f.OgniNome()

		if ogni(mondoScorta, func(vuota Scorta) bool {
			return esiste(mondoNome, func(nome Nome) bool { return f.Presente(vuota, nome) })
		}) {
			t.Fatal("non vale: esiste vuota tale che per ogni nome, f.Presente(vuota, nome) è false")
		}
	})
}

// esiste dice se fra i valori ce n'è uno di cui vale ciò che si chiede.
func esiste[T any](valori []T, vale func(T) bool) bool { return slices.ContainsFunc(valori, vale) }

// ogni dice se di ogni valore vale ciò che si chiede.
func ogni[T any](valori []T, vale func(T) bool) bool {
	return !slices.ContainsFunc(valori, func(valore T) bool { return !vale(valore) })
}
