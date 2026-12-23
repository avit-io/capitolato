// Code generated from scorta.capitolato. DO NOT EDIT.

package leggi

import (
	"slices"
	"testing"

	"pgregory.net/rapid"
)

// Fornito lega le parole di scorta.capitolato al modello, e dal modello pesca i casi.
// Un'operazione può modificare ciò che riceve: dopo, le leggi non lo usano più.
type Fornito[Scorta any, Nome comparable, Mossa any] interface {
	Nuova() Scorta
	Metti(Scorta, Nome, int) Scorta
	Carica(Scorta, Nome, int) Scorta
	Togli(Scorta, Nome) Scorta
	Quanto(Scorta, Nome) int
	Presente(Scorta, Nome) bool
	Vuota(Scorta) bool
	Nomi(Scorta) []Nome
	UnoDiOgnuno(Scorta, []Nome) Scorta
	Avvisa(Nome) Mossa
	Ordina(Nome, int) Mossa
	DaFare(Scorta, Nome) []Mossa

	CasoNome() *rapid.Generator[Nome]
	CasoScorta() *rapid.Generator[Scorta]
	CasoQuantità() *rapid.Generator[int]
	CasoPrima() *rapid.Generator[int]
	CasoDopo() *rapid.Generator[int]
	CasoPrimi() *rapid.Generator[[]Nome]
	CasoAltri() *rapid.Generator[[]Nome]

	// Ciò che una legge dice che c'è, lo dà il progetto. Il test non lo cerca: lo prova.
	// Da qui non si cambia ciò che si riceve, e non lo si dà indietro: semmai una copia.

	// «se-non-è-vuota-qualcosa-c-è» dice che c'è: nome.
	NomeSeNonÈVuotaQualcosaCÈ(scorta Scorta) Nome

	// «se-niente-c-è-è-vuota» suppone qualcosa di ogni nome: qui, uno di cui non è vero, se c'è.
	NomeSeNienteCÈÈVuota(scorta Scorta) Nome

	// «una-con-due-cose» dice che c'è: scorta.
	ScortaUnaConDueCose() Scorta

	// «una-con-due-cose» dice che c'è: nome.
	NomeUnaConDueCose(scorta Scorta) Nome

	// «una-con-due-cose» dice che c'è: altro.
	AltroUnaConDueCose(scorta Scorta, nome Nome) Nome

	// «chi-c-è-è-in-elenco» dice che c'è: prima-di-lui.
	PrimaDiLuiChiCÈÈInElenco(scorta Scorta, nome Nome) []Nome

	// «chi-c-è-è-in-elenco» dice che c'è: dopo-di-lui.
	DopoDiLuiChiCÈÈInElenco(scorta Scorta, nome Nome, primaDiLui []Nome) []Nome

	// Uguale a quello che riceve; cambiare l'uno non cambia l'altro.
	CopiaScorta(Scorta) Scorta

	// Se due valori sono uguali per chi li usa, anche se non sono lo stesso.
	UgualiMossa(Mossa, Mossa) bool
}

// Prova prova ogni legge di scorta.capitolato.
func Prova[Scorta any, Nome comparable, Mossa any](t *testing.T, f Fornito[Scorta, Nome, Mossa]) {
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
	t.Run("se-non-è-vuota-qualcosa-c-è", func(t *testing.T) { provaSeNonÈVuotaQualcosaCÈ(t, f) })
	t.Run("se-niente-c-è-è-vuota", func(t *testing.T) { provaSeNienteCÈÈVuota(t, f) })
	t.Run("una-con-due-cose/1", func(t *testing.T) { provaUnaConDueCose1(t, f) })
	t.Run("una-con-due-cose/2", func(t *testing.T) { provaUnaConDueCose2(t, f) })
	t.Run("una-con-due-cose/3", func(t *testing.T) { provaUnaConDueCose3(t, f) })
	t.Run("in-una-nuova-non-c-è-niente", func(t *testing.T) { provaInUnaNuovaNonCÈNiente(t, f) })
	t.Run("togliere-toglie-solo-quello/1", func(t *testing.T) { provaTogliereToglieSoloQuello1(t, f) })
	t.Run("togliere-toglie-solo-quello/2", func(t *testing.T) { provaTogliereToglieSoloQuello2(t, f) })
	t.Run("se-manca-si-avvisa-e-poi-si-ordina", func(t *testing.T) { provaSeMancaSiAvvisaEPoiSiOrdina(t, f) })
	t.Run("se-c-è-non-c-è-da-fare", func(t *testing.T) { provaSeCÈNonCÈDaFare(t, f) })
	t.Run("chi-c-è-è-in-elenco", func(t *testing.T) { provaChiCÈÈInElenco(t, f) })
	t.Run("un-nome-nuovo-allunga-l-elenco", func(t *testing.T) { provaUnNomeNuovoAllungaLElenco(t, f) })
	t.Run("in-due-volte-è-lo-stesso", func(t *testing.T) { provaInDueVolteÈLoStesso(t, f) })
}

func provaUnaNuovaÈVuota[Scorta any, Nome comparable, Mossa any](t *testing.T, f Fornito[Scorta, Nome, Mossa]) {
	rapid.Check(t, func(t *rapid.T) {
		nome := f.CasoNome().Draw(t, "nome")

		uno := f.Quanto(f.Nuova(), nome)
		if uno != 0 {
			t.Fatalf("f.Quanto(f.Nuova(), nome) è %v, e doveva essere 0", uno)
		}
	})
}

func provaMessoSiRitrova[Scorta any, Nome comparable, Mossa any](t *testing.T, f Fornito[Scorta, Nome, Mossa]) {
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

func provaToltoÈZero[Scorta any, Nome comparable, Mossa any](t *testing.T, f Fornito[Scorta, Nome, Mossa]) {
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

func provaMettereLasciaGliAltri[Scorta any, Nome comparable, Mossa any](t *testing.T, f Fornito[Scorta, Nome, Mossa]) {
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

func provaMettereNonNePortaAltri[Scorta any, Nome comparable, Mossa any](t *testing.T, f Fornito[Scorta, Nome, Mossa]) {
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

func provaTogliereLasciaGliAltri[Scorta any, Nome comparable, Mossa any](t *testing.T, f Fornito[Scorta, Nome, Mossa]) {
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

func provaCaricareSomma[Scorta any, Nome comparable, Mossa any](t *testing.T, f Fornito[Scorta, Nome, Mossa]) {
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

func provaLOrdineNonConta[Scorta any, Nome comparable, Mossa any](t *testing.T, f Fornito[Scorta, Nome, Mossa]) {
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

func provaAssenteÈZero[Scorta any, Nome comparable, Mossa any](t *testing.T, f Fornito[Scorta, Nome, Mossa]) {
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

func provaMessoÈPresente[Scorta any, Nome comparable, Mossa any](t *testing.T, f Fornito[Scorta, Nome, Mossa]) {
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

func provaSeNonÈVuotaQualcosaCÈ[Scorta any, Nome comparable, Mossa any](t *testing.T, f Fornito[Scorta, Nome, Mossa]) {
	rapid.Check(t, func(t *rapid.T) {
		scorta := f.CasoScorta().Draw(t, "scorta")
		if f.Vuota(scorta) {
			t.Skip("la legge non ne parla")
		}
		nome := f.NomeSeNonÈVuotaQualcosaCÈ(scorta)
		t.Logf("nome, che dà il progetto: %v", nome)

		uno := f.Presente(scorta, nome)
		if !uno {
			t.Fatalf("f.Presente(scorta, nome) è %v, e doveva essere true", uno)
		}
	})
}

func provaSeNienteCÈÈVuota[Scorta any, Nome comparable, Mossa any](t *testing.T, f Fornito[Scorta, Nome, Mossa]) {
	rapid.Check(t, func(t *rapid.T) {
		scorta := f.CasoScorta().Draw(t, "scorta")
		nome := f.NomeSeNienteCÈÈVuota(scorta)
		t.Logf("nome, che dà il progetto: %v", nome)
		if f.Presente(scorta, nome) {
			t.Skip("la legge non ne parla")
		}

		uno := f.Vuota(scorta)
		if !uno {
			t.Fatalf("f.Vuota(scorta) è %v, e doveva essere true", uno)
		}
	})
}

func provaUnaConDueCose1[Scorta any, Nome comparable, Mossa any](t *testing.T, f Fornito[Scorta, Nome, Mossa]) {
	rapid.Check(t, func(t *rapid.T) {
		scorta := f.ScortaUnaConDueCose()
		t.Logf("scorta, che dà il progetto: %v", scorta)
		nome := f.NomeUnaConDueCose(scorta)
		t.Logf("nome, che dà il progetto: %v", nome)
		altro := f.AltroUnaConDueCose(scorta, nome)
		t.Logf("altro, che dà il progetto: %v", altro)

		if altro == nome {
			t.Fatalf("nome è %v, altro è %v, e non dovevano essere uguali", nome, altro)
		}
	})
}

func provaUnaConDueCose2[Scorta any, Nome comparable, Mossa any](t *testing.T, f Fornito[Scorta, Nome, Mossa]) {
	rapid.Check(t, func(t *rapid.T) {
		scorta := f.ScortaUnaConDueCose()
		t.Logf("scorta, che dà il progetto: %v", scorta)
		nome := f.NomeUnaConDueCose(scorta)
		t.Logf("nome, che dà il progetto: %v", nome)

		uno := f.Presente(scorta, nome)
		if !uno {
			t.Fatalf("f.Presente(scorta, nome) è %v, e doveva essere true", uno)
		}
	})
}

func provaUnaConDueCose3[Scorta any, Nome comparable, Mossa any](t *testing.T, f Fornito[Scorta, Nome, Mossa]) {
	rapid.Check(t, func(t *rapid.T) {
		scorta := f.ScortaUnaConDueCose()
		t.Logf("scorta, che dà il progetto: %v", scorta)
		nome := f.NomeUnaConDueCose(scorta)
		t.Logf("nome, che dà il progetto: %v", nome)
		altro := f.AltroUnaConDueCose(scorta, nome)
		t.Logf("altro, che dà il progetto: %v", altro)

		uno := f.Presente(scorta, altro)
		if !uno {
			t.Fatalf("f.Presente(scorta, altro) è %v, e doveva essere true", uno)
		}
	})
}

func provaInUnaNuovaNonCÈNiente[Scorta any, Nome comparable, Mossa any](t *testing.T, f Fornito[Scorta, Nome, Mossa]) {
	rapid.Check(t, func(t *rapid.T) {
		nome := f.CasoNome().Draw(t, "nome")

		uno := f.Presente(f.Nuova(), nome)
		if uno {
			t.Fatalf("f.Presente(f.Nuova(), nome) è %v, e non doveva essere true", uno)
		}
	})
}

func provaTogliereToglieSoloQuello1[Scorta any, Nome comparable, Mossa any](t *testing.T, f Fornito[Scorta, Nome, Mossa]) {
	rapid.Check(t, func(t *rapid.T) {
		scorta := f.CasoScorta().Draw(t, "scorta")
		nome := f.CasoNome().Draw(t, "nome")

		dopo := f.Presente(f.Togli(scorta, nome), nome)
		if dopo {
			t.Fatalf("f.Presente(f.Togli(scorta, nome), nome) è %v, e doveva essere false", dopo)
		}
	})
}

func provaTogliereToglieSoloQuello2[Scorta any, Nome comparable, Mossa any](t *testing.T, f Fornito[Scorta, Nome, Mossa]) {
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

		dopo := f.Presente(f.Togli(scorta, nome), altro)
		if !dopo {
			t.Fatalf("f.Presente(f.Togli(scorta, nome), altro) è %v, e doveva essere true", dopo)
		}
	})
}

func provaSeMancaSiAvvisaEPoiSiOrdina[Scorta any, Nome comparable, Mossa any](t *testing.T, f Fornito[Scorta, Nome, Mossa]) {
	rapid.Check(t, func(t *rapid.T) {
		scorta := f.CasoScorta().Draw(t, "scorta")
		nome := f.CasoNome().Draw(t, "nome")
		if f.Presente(scorta, nome) {
			t.Skip("la legge non ne parla")
		}

		uno := f.DaFare(scorta, nome)
		altro := []Mossa{f.Avvisa(nome), f.Ordina(nome, 10)}
		if !slices.EqualFunc(altro, uno, f.UgualiMossa) {
			t.Fatalf("f.DaFare(scorta, nome) è %v, []Mossa{f.Avvisa(nome), f.Ordina(nome, 10)} è %v", uno, altro)
		}
	})
}

func provaSeCÈNonCÈDaFare[Scorta any, Nome comparable, Mossa any](t *testing.T, f Fornito[Scorta, Nome, Mossa]) {
	rapid.Check(t, func(t *rapid.T) {
		scorta := f.CasoScorta().Draw(t, "scorta")
		nome := f.CasoNome().Draw(t, "nome")
		if !f.Presente(scorta, nome) {
			t.Skip("la legge non ne parla")
		}

		uno := f.DaFare(scorta, nome)
		if len(uno) != 0 {
			t.Fatalf("f.DaFare(scorta, nome) è %v, e doveva essere vuota", uno)
		}
	})
}

func provaChiCÈÈInElenco[Scorta any, Nome comparable, Mossa any](t *testing.T, f Fornito[Scorta, Nome, Mossa]) {
	rapid.Check(t, func(t *rapid.T) {
		scorta := f.CasoScorta().Draw(t, "scorta")
		nome := f.CasoNome().Draw(t, "nome")
		if !f.Presente(scorta, nome) {
			t.Skip("la legge non ne parla")
		}
		primaDiLui := f.PrimaDiLuiChiCÈÈInElenco(scorta, nome)
		t.Logf("prima-di-lui, che dà il progetto: %v", primaDiLui)
		dopoDiLui := f.DopoDiLuiChiCÈÈInElenco(scorta, nome, primaDiLui)
		t.Logf("dopo-di-lui, che dà il progetto: %v", dopoDiLui)

		uno := f.Nomi(scorta)
		altro := slices.Concat(primaDiLui, slices.Concat([]Nome{nome}, dopoDiLui))
		if !slices.Equal(altro, uno) {
			t.Fatalf("f.Nomi(scorta) è %v, slices.Concat(primaDiLui, slices.Concat([]Nome{nome}, dopoDiLui)) è %v", uno, altro)
		}
	})
}

func provaUnNomeNuovoAllungaLElenco[Scorta any, Nome comparable, Mossa any](t *testing.T, f Fornito[Scorta, Nome, Mossa]) {
	rapid.Check(t, func(t *rapid.T) {
		scorta := f.CasoScorta().Draw(t, "scorta")
		nome := f.CasoNome().Draw(t, "nome")
		if f.Presente(scorta, nome) {
			t.Skip("la legge non ne parla")
		}

		prima := len(f.Nomi(scorta)) + 1
		dopo := len(f.Nomi(f.Metti(scorta, nome, 1)))
		if dopo != prima {
			t.Fatalf("len(f.Nomi(scorta)) + 1 è %v, len(f.Nomi(f.Metti(scorta, nome, 1))) è %v", prima, dopo)
		}
	})
}

func provaInDueVolteÈLoStesso[Scorta any, Nome comparable, Mossa any](t *testing.T, f Fornito[Scorta, Nome, Mossa]) {
	rapid.Check(t, func(t *rapid.T) {
		scorta := f.CasoScorta().Draw(t, "scorta")
		primi := f.CasoPrimi().Draw(t, "primi")
		altri := f.CasoAltri().Draw(t, "altri")
		nome := f.CasoNome().Draw(t, "nome")

		uno := f.Quanto(f.UnoDiOgnuno(f.CopiaScorta(scorta), slices.Concat(primi, altri)), nome)
		altro := f.Quanto(f.UnoDiOgnuno(f.UnoDiOgnuno(f.CopiaScorta(scorta), slices.Clone(primi)), slices.Clone(altri)), nome)
		if altro != uno {
			t.Fatalf("f.Quanto(f.UnoDiOgnuno(f.CopiaScorta(scorta), slices.Concat(primi, altri)), nome) è %v, f.Quanto(f.UnoDiOgnuno(f.UnoDiOgnuno(f.CopiaScorta(scorta), slices.Clone(primi)), slices.Clone(altri)), nome) è %v", uno, altro)
		}
	})
}
