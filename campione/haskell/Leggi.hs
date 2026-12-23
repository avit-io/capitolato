{-# LANGUAGE OverloadedStrings #-}

-- Generato da scorta.capitolato. Non si cambia a mano.
module Leggi (Fornito (..), prova) where

import Hedgehog

-- | Lega le parole di scorta.capitolato al modello, e dal modello pesca i casi.
data Fornito scorta nome = Fornito
  { nuova :: scorta
  , metti :: scorta -> nome -> Int -> scorta
  , carica :: scorta -> nome -> Int -> scorta
  , togli :: scorta -> nome -> scorta
  , quanto :: scorta -> nome -> Int
  , presente :: scorta -> nome -> Bool
  , casoNome :: Gen nome
  , casoScorta :: Gen scorta
  , casoQuantità :: Gen Int
  , casoPrima :: Gen Int
  , casoDopo :: Gen Int
  }

-- | Ogni legge di scorta.capitolato.
prova :: (Show scorta, Eq nome, Show nome) => Fornito scorta nome -> Group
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
    ]

unaNuovaÈVuota :: (Show scorta, Eq nome, Show nome) => Fornito scorta nome -> Property
unaNuovaÈVuota f = withDiscards 1900 . property $ do
  nome <- forAll (casoNome f)
  quanto f (nuova f) nome === 0

messoSiRitrova :: (Show scorta, Eq nome, Show nome) => Fornito scorta nome -> Property
messoSiRitrova f = withDiscards 1900 . property $ do
  scorta <- forAll (casoScorta f)
  nome <- forAll (casoNome f)
  quantità <- forAll (casoQuantità f)
  quanto f (metti f scorta nome quantità) nome === quantità

toltoÈZero :: (Show scorta, Eq nome, Show nome) => Fornito scorta nome -> Property
toltoÈZero f = withDiscards 1900 . property $ do
  scorta <- forAll (casoScorta f)
  nome <- forAll (casoNome f)
  if presente f scorta nome then pure () else discard
  quanto f (togli f scorta nome) nome === 0

mettereLasciaGliAltri :: (Show scorta, Eq nome, Show nome) => Fornito scorta nome -> Property
mettereLasciaGliAltri f = withDiscards 1900 . property $ do
  scorta <- forAll (casoScorta f)
  nome <- forAll (casoNome f)
  altro <- forAll (casoNome f)
  quantità <- forAll (casoQuantità f)
  if nome /= altro then pure () else discard
  if presente f scorta altro then pure () else discard
  quanto f (metti f scorta nome quantità) altro === quanto f scorta altro

mettereNonNePortaAltri :: (Show scorta, Eq nome, Show nome) => Fornito scorta nome -> Property
mettereNonNePortaAltri f = withDiscards 1900 . property $ do
  scorta <- forAll (casoScorta f)
  nome <- forAll (casoNome f)
  altro <- forAll (casoNome f)
  quantità <- forAll (casoQuantità f)
  if nome /= altro then pure () else discard
  if not (presente f scorta altro) then pure () else discard
  presente f (metti f scorta nome quantità) altro === False

togliereLasciaGliAltri :: (Show scorta, Eq nome, Show nome) => Fornito scorta nome -> Property
togliereLasciaGliAltri f = withDiscards 1900 . property $ do
  scorta <- forAll (casoScorta f)
  nome <- forAll (casoNome f)
  altro <- forAll (casoNome f)
  if nome /= altro then pure () else discard
  if presente f scorta altro then pure () else discard
  quanto f (togli f scorta nome) altro === quanto f scorta altro

caricareSomma :: (Show scorta, Eq nome, Show nome) => Fornito scorta nome -> Property
caricareSomma f = withDiscards 1900 . property $ do
  scorta <- forAll (casoScorta f)
  nome <- forAll (casoNome f)
  quantità <- forAll (casoQuantità f)
  quanto f (carica f scorta nome quantità) nome === quanto f scorta nome + quantità

lOrdineNonConta :: (Show scorta, Eq nome, Show nome) => Fornito scorta nome -> Property
lOrdineNonConta f = withDiscards 1900 . property $ do
  scorta <- forAll (casoScorta f)
  nome <- forAll (casoNome f)
  altro <- forAll (casoNome f)
  prima <- forAll (casoPrima f)
  dopo <- forAll (casoDopo f)
  if nome /= altro then pure () else discard
  quanto f (metti f (metti f scorta nome prima) altro dopo) nome === quanto f (metti f (metti f scorta altro dopo) nome prima) nome

assenteÈZero :: (Show scorta, Eq nome, Show nome) => Fornito scorta nome -> Property
assenteÈZero f = withDiscards 1900 . property $ do
  scorta <- forAll (casoScorta f)
  nome <- forAll (casoNome f)
  if not (presente f scorta nome) then pure () else discard
  quanto f scorta nome === 0

messoÈPresente :: (Show scorta, Eq nome, Show nome) => Fornito scorta nome -> Property
messoÈPresente f = withDiscards 1900 . property $ do
  scorta <- forAll (casoScorta f)
  nome <- forAll (casoNome f)
  quantità <- forAll (casoQuantità f)
  if quantità /= 0 then pure () else discard
  presente f (metti f scorta nome quantità) nome === True
