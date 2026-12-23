{-# LANGUAGE OverloadedStrings #-}

-- Generato da scorta.capitolato. Non si cambia a mano.
module Leggi (Fornito (..), prova) where

import Hedgehog

-- | Lega le parole di scorta.capitolato al modello, e dal modello pesca i casi.
data Fornito scorta nome mossa = Fornito
  { nuova :: scorta
  , metti :: scorta -> nome -> Int -> scorta
  , carica :: scorta -> nome -> Int -> scorta
  , togli :: scorta -> nome -> scorta
  , quanto :: scorta -> nome -> Int
  , presente :: scorta -> nome -> Bool
  , vuota :: scorta -> Bool
  , nomi :: scorta -> [nome]
  , unoDiOgnuno :: scorta -> [nome] -> scorta
  , avvisa :: nome -> mossa
  , ordina :: nome -> Int -> mossa
  , daFare :: scorta -> nome -> [mossa]
  , casoNome :: Gen nome
  , casoScorta :: Gen scorta
  , casoQuantità :: Gen Int
  , casoPrima :: Gen Int
  , casoDopo :: Gen Int
  , casoPrimi :: Gen [nome]
  , casoAltri :: Gen [nome]
  , nomeSeNonÈVuotaQualcosaCÈ :: scorta -> nome
    -- ^ «se-non-è-vuota-qualcosa-c-è» dice che c'è: nome.
  , nomeSeNienteCÈÈVuota :: scorta -> nome
    -- ^ «se-niente-c-è-è-vuota» suppone qualcosa di ogni nome: qui, uno di cui non è vero, se c'è.
  , scortaUnaConDueCose :: scorta
    -- ^ «una-con-due-cose» dice che c'è: scorta.
  , nomeUnaConDueCose :: scorta -> nome
    -- ^ «una-con-due-cose» dice che c'è: nome.
  , altroUnaConDueCose :: scorta -> nome -> nome
    -- ^ «una-con-due-cose» dice che c'è: altro.
  , primaDiLuiChiCÈÈInElenco :: scorta -> nome -> [nome]
    -- ^ «chi-c-è-è-in-elenco» dice che c'è: prima-di-lui.
  , dopoDiLuiChiCÈÈInElenco :: scorta -> nome -> [nome] -> [nome]
    -- ^ «chi-c-è-è-in-elenco» dice che c'è: dopo-di-lui.
  }

-- | Ogni legge di scorta.capitolato.
prova :: (Show scorta, Eq nome, Show nome, Eq mossa, Show mossa) => Fornito scorta nome mossa -> Group
prova f =
  Group
    "scorta.capitolato"
    [ ("una-nuova-è-vuota", unaNuovaÈVuota f)
    , ("messo-si-ritrova", messoSiRitrova f)
    , ("tolto-è-zero", toltoÈZero f)
    , ("mettere-lascia-gli-altri", mettereLasciaGliAltri f)
    , ("mettere-non-ne-porta-altri", mettereNonNePortaAltri f)
    , ("togliere-lascia-gli-altri", togliereLasciaGliAltri f)
    , ("caricare-somma", caricareSomma f)
    , ("l-ordine-non-conta", lOrdineNonConta f)
    , ("assente-è-zero", assenteÈZero f)
    , ("messo-è-presente", messoÈPresente f)
    , ("se-non-è-vuota-qualcosa-c-è", seNonÈVuotaQualcosaCÈ f)
    , ("se-niente-c-è-è-vuota", seNienteCÈÈVuota f)
    , ("una-con-due-cose/1", unaConDueCose1 f)
    , ("una-con-due-cose/2", unaConDueCose2 f)
    , ("una-con-due-cose/3", unaConDueCose3 f)
    , ("in-una-nuova-non-c-è-niente", inUnaNuovaNonCÈNiente f)
    , ("togliere-toglie-solo-quello/1", togliereToglieSoloQuello1 f)
    , ("togliere-toglie-solo-quello/2", togliereToglieSoloQuello2 f)
    , ("se-manca-si-avvisa-e-poi-si-ordina", seMancaSiAvvisaEPoiSiOrdina f)
    , ("se-c-è-non-c-è-da-fare", seCÈNonCÈDaFare f)
    , ("chi-c-è-è-in-elenco", chiCÈÈInElenco f)
    , ("un-nome-nuovo-allunga-l-elenco", unNomeNuovoAllungaLElenco f)
    , ("in-due-volte-è-lo-stesso", inDueVolteÈLoStesso f)
    ]

unaNuovaÈVuota :: (Show scorta, Eq nome, Show nome, Eq mossa, Show mossa) => Fornito scorta nome mossa -> Property
unaNuovaÈVuota f = withDiscards 1900 . property $ do
  nome <- forAll (casoNome f)
  quanto f (nuova f) nome === 0

messoSiRitrova :: (Show scorta, Eq nome, Show nome, Eq mossa, Show mossa) => Fornito scorta nome mossa -> Property
messoSiRitrova f = withDiscards 1900 . property $ do
  scorta <- forAll (casoScorta f)
  nome <- forAll (casoNome f)
  quantità <- forAll (casoQuantità f)
  quanto f (metti f scorta nome quantità) nome === quantità

toltoÈZero :: (Show scorta, Eq nome, Show nome, Eq mossa, Show mossa) => Fornito scorta nome mossa -> Property
toltoÈZero f = withDiscards 1900 . property $ do
  scorta <- forAll (casoScorta f)
  nome <- forAll (casoNome f)
  if presente f scorta nome then pure () else discard
  quanto f (togli f scorta nome) nome === 0

mettereLasciaGliAltri :: (Show scorta, Eq nome, Show nome, Eq mossa, Show mossa) => Fornito scorta nome mossa -> Property
mettereLasciaGliAltri f = withDiscards 1900 . property $ do
  scorta <- forAll (casoScorta f)
  nome <- forAll (casoNome f)
  altro <- forAll (casoNome f)
  quantità <- forAll (casoQuantità f)
  if nome /= altro then pure () else discard
  if presente f scorta altro then pure () else discard
  quanto f (metti f scorta nome quantità) altro === quanto f scorta altro

mettereNonNePortaAltri :: (Show scorta, Eq nome, Show nome, Eq mossa, Show mossa) => Fornito scorta nome mossa -> Property
mettereNonNePortaAltri f = withDiscards 1900 . property $ do
  scorta <- forAll (casoScorta f)
  nome <- forAll (casoNome f)
  altro <- forAll (casoNome f)
  quantità <- forAll (casoQuantità f)
  if nome /= altro then pure () else discard
  if not (presente f scorta altro) then pure () else discard
  presente f (metti f scorta nome quantità) altro === False

togliereLasciaGliAltri :: (Show scorta, Eq nome, Show nome, Eq mossa, Show mossa) => Fornito scorta nome mossa -> Property
togliereLasciaGliAltri f = withDiscards 1900 . property $ do
  scorta <- forAll (casoScorta f)
  nome <- forAll (casoNome f)
  altro <- forAll (casoNome f)
  if nome /= altro then pure () else discard
  if presente f scorta altro then pure () else discard
  quanto f (togli f scorta nome) altro === quanto f scorta altro

caricareSomma :: (Show scorta, Eq nome, Show nome, Eq mossa, Show mossa) => Fornito scorta nome mossa -> Property
caricareSomma f = withDiscards 1900 . property $ do
  scorta <- forAll (casoScorta f)
  nome <- forAll (casoNome f)
  quantità <- forAll (casoQuantità f)
  quanto f (carica f scorta nome quantità) nome === quanto f scorta nome + quantità

lOrdineNonConta :: (Show scorta, Eq nome, Show nome, Eq mossa, Show mossa) => Fornito scorta nome mossa -> Property
lOrdineNonConta f = withDiscards 1900 . property $ do
  scorta <- forAll (casoScorta f)
  nome <- forAll (casoNome f)
  altro <- forAll (casoNome f)
  prima <- forAll (casoPrima f)
  dopo <- forAll (casoDopo f)
  if nome /= altro then pure () else discard
  quanto f (metti f (metti f scorta nome prima) altro dopo) nome === quanto f (metti f (metti f scorta altro dopo) nome prima) nome

assenteÈZero :: (Show scorta, Eq nome, Show nome, Eq mossa, Show mossa) => Fornito scorta nome mossa -> Property
assenteÈZero f = withDiscards 1900 . property $ do
  scorta <- forAll (casoScorta f)
  nome <- forAll (casoNome f)
  if not (presente f scorta nome) then pure () else discard
  quanto f scorta nome === 0

messoÈPresente :: (Show scorta, Eq nome, Show nome, Eq mossa, Show mossa) => Fornito scorta nome mossa -> Property
messoÈPresente f = withDiscards 1900 . property $ do
  scorta <- forAll (casoScorta f)
  nome <- forAll (casoNome f)
  quantità <- forAll (casoQuantità f)
  if quantità /= 0 then pure () else discard
  presente f (metti f scorta nome quantità) nome === True

seNonÈVuotaQualcosaCÈ :: (Show scorta, Eq nome, Show nome, Eq mossa, Show mossa) => Fornito scorta nome mossa -> Property
seNonÈVuotaQualcosaCÈ f = withDiscards 1900 . property $ do
  scorta <- forAll (casoScorta f)
  if not (vuota f scorta) then pure () else discard
  nome <- eval (nomeSeNonÈVuotaQualcosaCÈ f scorta)
  annotateShow nome
  presente f scorta nome === True

seNienteCÈÈVuota :: (Show scorta, Eq nome, Show nome, Eq mossa, Show mossa) => Fornito scorta nome mossa -> Property
seNienteCÈÈVuota f = withDiscards 1900 . property $ do
  scorta <- forAll (casoScorta f)
  nome <- eval (nomeSeNienteCÈÈVuota f scorta)
  annotateShow nome
  if not (presente f scorta nome) then pure () else discard
  vuota f scorta === True

unaConDueCose1 :: (Show scorta, Eq nome, Show nome, Eq mossa, Show mossa) => Fornito scorta nome mossa -> Property
unaConDueCose1 f = withDiscards 1900 . property $ do
  scorta <- eval (scortaUnaConDueCose f)
  annotateShow scorta
  nome <- eval (nomeUnaConDueCose f scorta)
  annotateShow nome
  altro <- eval (altroUnaConDueCose f scorta nome)
  annotateShow altro
  nome /== altro

unaConDueCose2 :: (Show scorta, Eq nome, Show nome, Eq mossa, Show mossa) => Fornito scorta nome mossa -> Property
unaConDueCose2 f = withDiscards 1900 . property $ do
  scorta <- eval (scortaUnaConDueCose f)
  annotateShow scorta
  nome <- eval (nomeUnaConDueCose f scorta)
  annotateShow nome
  presente f scorta nome === True

unaConDueCose3 :: (Show scorta, Eq nome, Show nome, Eq mossa, Show mossa) => Fornito scorta nome mossa -> Property
unaConDueCose3 f = withDiscards 1900 . property $ do
  scorta <- eval (scortaUnaConDueCose f)
  annotateShow scorta
  nome <- eval (nomeUnaConDueCose f scorta)
  annotateShow nome
  altro <- eval (altroUnaConDueCose f scorta nome)
  annotateShow altro
  presente f scorta altro === True

inUnaNuovaNonCÈNiente :: (Show scorta, Eq nome, Show nome, Eq mossa, Show mossa) => Fornito scorta nome mossa -> Property
inUnaNuovaNonCÈNiente f = withDiscards 1900 . property $ do
  nome <- forAll (casoNome f)
  presente f (nuova f) nome /== True

togliereToglieSoloQuello1 :: (Show scorta, Eq nome, Show nome, Eq mossa, Show mossa) => Fornito scorta nome mossa -> Property
togliereToglieSoloQuello1 f = withDiscards 1900 . property $ do
  scorta <- forAll (casoScorta f)
  nome <- forAll (casoNome f)
  presente f (togli f scorta nome) nome === False

togliereToglieSoloQuello2 :: (Show scorta, Eq nome, Show nome, Eq mossa, Show mossa) => Fornito scorta nome mossa -> Property
togliereToglieSoloQuello2 f = withDiscards 1900 . property $ do
  scorta <- forAll (casoScorta f)
  nome <- forAll (casoNome f)
  altro <- forAll (casoNome f)
  if nome /= altro then pure () else discard
  if presente f scorta altro then pure () else discard
  presente f (togli f scorta nome) altro === True

seMancaSiAvvisaEPoiSiOrdina :: (Show scorta, Eq nome, Show nome, Eq mossa, Show mossa) => Fornito scorta nome mossa -> Property
seMancaSiAvvisaEPoiSiOrdina f = withDiscards 1900 . property $ do
  scorta <- forAll (casoScorta f)
  nome <- forAll (casoNome f)
  if not (presente f scorta nome) then pure () else discard
  daFare f scorta nome === [avvisa f nome, ordina f nome 10]

seCÈNonCÈDaFare :: (Show scorta, Eq nome, Show nome, Eq mossa, Show mossa) => Fornito scorta nome mossa -> Property
seCÈNonCÈDaFare f = withDiscards 1900 . property $ do
  scorta <- forAll (casoScorta f)
  nome <- forAll (casoNome f)
  if presente f scorta nome then pure () else discard
  daFare f scorta nome === []

chiCÈÈInElenco :: (Show scorta, Eq nome, Show nome, Eq mossa, Show mossa) => Fornito scorta nome mossa -> Property
chiCÈÈInElenco f = withDiscards 1900 . property $ do
  scorta <- forAll (casoScorta f)
  nome <- forAll (casoNome f)
  if presente f scorta nome then pure () else discard
  primaDiLui <- eval (primaDiLuiChiCÈÈInElenco f scorta nome)
  annotateShow primaDiLui
  dopoDiLui <- eval (dopoDiLuiChiCÈÈInElenco f scorta nome primaDiLui)
  annotateShow dopoDiLui
  nomi f scorta === primaDiLui <> [nome] <> dopoDiLui

unNomeNuovoAllungaLElenco :: (Show scorta, Eq nome, Show nome, Eq mossa, Show mossa) => Fornito scorta nome mossa -> Property
unNomeNuovoAllungaLElenco f = withDiscards 1900 . property $ do
  scorta <- forAll (casoScorta f)
  nome <- forAll (casoNome f)
  if not (presente f scorta nome) then pure () else discard
  length (nomi f (metti f scorta nome 1)) === length (nomi f scorta) + 1

inDueVolteÈLoStesso :: (Show scorta, Eq nome, Show nome, Eq mossa, Show mossa) => Fornito scorta nome mossa -> Property
inDueVolteÈLoStesso f = withDiscards 1900 . property $ do
  scorta <- forAll (casoScorta f)
  primi <- forAll (casoPrimi f)
  altri <- forAll (casoAltri f)
  nome <- forAll (casoNome f)
  quanto f (unoDiOgnuno f scorta (primi <> altri)) nome === quanto f (unoDiOgnuno f (unoDiOgnuno f scorta primi) altri) nome
