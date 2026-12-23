{-# LANGUAGE OverloadedStrings #-}

-- | Il modello è una mappa: qui un valore non cambia, se ne fa un altro.
module Main (main) where

import Control.Monad (unless)
import qualified Data.Map.Strict as Map
import Hedgehog (Gen, checkSequential)
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import Leggi
import System.Environment (lookupEnv)
import System.Exit (exitFailure)

type Magazzino = Map.Map String Int

nostro :: Fornito Magazzino String
nostro =
  Fornito
    { nuova = Map.empty
    , metti = \magazzino nome quantità -> Map.insert nome quantità magazzino
    , carica = \magazzino nome quantità -> Map.insertWith (+) nome quantità magazzino
    , togli = flip Map.delete
    , quanto = \magazzino nome -> Map.findWithDefault 0 nome magazzino
    , presente = flip Map.member
    , vuota = Map.null
    , casoNome = unNome
    , casoScorta = Gen.map (Range.linear 0 4) ((,) <$> unNome <*> unaQuantità)
    , casoQuantità = unaQuantità
    , casoPrima = unaQuantità
    , casoDopo = unaQuantità
    , -- Ciò che le leggi dicono che c'è.
      nomeSeNonÈVuotaQualcosaCÈ = fst . Map.findMin
    , nomeSeNienteCÈÈVuota = maybe "viti" fst . Map.lookupMin
    , scortaUnaConDueCose = Map.fromList [("viti", 3), ("dadi", 5)]
    , nomeUnaConDueCose = fst . Map.findMin
    , altroUnaConDueCose = \magazzino _ -> fst (Map.findMax magazzino)
    }
  where
    unNome = Gen.element ["viti", "dadi", "chiodi"] :: Gen String
    unaQuantità = Gen.int (Range.linear 0 100)

-- | Rotto apposta, in un modo che ha un nome: se passa lo stesso, è il traduttore a non andare.
rotto :: String -> Fornito Magazzino String
rotto = \modo -> case modo of
  "dimentica" -> nostro {metti = \_ nome quantità -> Map.singleton nome quantità}
  "non-toglie" -> nostro {togli = const}
  "toglie-tutto" -> nostro {togli = \_ _ -> Map.empty}
  "sostituisce" -> nostro {carica = metti nostro}
  "mai" -> nostro {presente = \_ _ -> False}
  "sempre" -> nostro {presente = \_ _ -> True}
  "mai-vuota" -> nostro {vuota = const False}
  -- Qui il programma è giusto, ed è rotto ciò che gli sta intorno.
  "nome-sbagliato" -> nostro {nomeSeNonÈVuotaQualcosaCÈ = const "bulloni"}
  "casi-poveri" -> nostro {casoScorta = pure Map.empty}
  _ -> nostro

main :: IO ()
main = do
  modo <- lookupEnv "ROTTO"
  bene <- checkSequential (prova (maybe nostro rotto modo))
  unless bene exitFailure
