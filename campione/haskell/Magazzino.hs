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

-- | Ciò che c'è da fare per un nome.
data Mossa = Avvisa String | Ordina String Int
  deriving (Eq, Show)

nostro :: Fornito Magazzino String Mossa
nostro =
  Fornito
    { nuova = Map.empty
    , metti = \magazzino nome quantità -> Map.insert nome quantità magazzino
    , carica = \magazzino nome quantità -> Map.insertWith (+) nome quantità magazzino
    , togli = flip Map.delete
    , quanto = \magazzino nome -> Map.findWithDefault 0 nome magazzino
    , presente = flip Map.member
    , vuota = Map.null
    , nomi = Map.keys
    , unoDiOgnuno = foldl (\magazzino nome -> Map.insertWith (+) nome 1 magazzino)
    , avvisa = Avvisa
    , ordina = Ordina
    , daFare = \magazzino nome -> if Map.member nome magazzino then [] else [Avvisa nome, Ordina nome 10]
    , casoNome = unNome
    , casoScorta = Gen.map (Range.linear 0 4) ((,) <$> unNome <*> unaQuantità)
    , casoQuantità = unaQuantità
    , casoPrima = unaQuantità
    , casoDopo = unaQuantità
    , casoPrimi = Gen.list (Range.linear 0 5) unNome
    , casoAltri = Gen.list (Range.linear 0 5) unNome
    , -- Ciò che le leggi dicono che c'è.
      nomeSeNonÈVuotaQualcosaCÈ = fst . Map.findMin
    , nomeSeNienteCÈÈVuota = maybe "viti" fst . Map.lookupMin
    , scortaUnaConDueCose = Map.fromList [("viti", 3), ("dadi", 5)]
    , primaDiLuiChiCÈÈInElenco = \magazzino nome -> takeWhile (/= nome) (Map.keys magazzino)
    , dopoDiLuiChiCÈÈInElenco = \magazzino _ prima -> drop (length prima + 1) (Map.keys magazzino)
    , nomeUnaConDueCose = fst . Map.findMin
    , altroUnaConDueCose = \magazzino _ -> fst (Map.findMax magazzino)
    }
  where
    unNome = Gen.element ["viti", "dadi", "chiodi"] :: Gen String
    unaQuantità = Gen.int (Range.linear 0 100)

-- | Rotto apposta, in un modo che ha un nome: se passa lo stesso, è il traduttore a non andare.
rotto :: String -> Fornito Magazzino String Mossa
rotto = \modo -> case modo of
  "dimentica" -> nostro {metti = \_ nome quantità -> Map.singleton nome quantità}
  "non-toglie" -> nostro {togli = const}
  "toglie-tutto" -> nostro {togli = \_ _ -> Map.empty}
  "sostituisce" -> nostro {carica = metti nostro}
  "mai" -> nostro {presente = \_ _ -> False}
  "sempre" -> nostro {presente = \_ _ -> True}
  "mai-vuota" -> nostro {vuota = const False}
  "al-contrario" -> nostro {daFare = \magazzino nome -> reverse (daFare nostro magazzino nome)}
  "salta-uno" -> nostro {nomi = drop 1 . Map.keys}
  "solo-il-primo" -> nostro {unoDiOgnuno = \magazzino -> unoDiOgnuno nostro magazzino . take 1}
  -- Qui il programma è giusto, ed è rotto ciò che gli sta intorno.
  "nome-sbagliato" -> nostro {nomeSeNonÈVuotaQualcosaCÈ = const "bulloni"}
  "casi-poveri" -> nostro {casoScorta = pure Map.empty}
  _ -> nostro

main :: IO ()
main = do
  modo <- lookupEnv "ROTTO"
  bene <- checkSequential (prova (maybe nostro rotto modo))
  unless bene exitFailure
