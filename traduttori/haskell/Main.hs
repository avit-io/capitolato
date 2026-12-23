{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Writes, from the data of a specification on stdin, a module of laws for Hedgehog.
--
-- > capitolato scorta.capitolato | runghc Main.hs Leggi > Leggi.hs
--
-- What it writes knows no type of the project: a type of the specification is a type variable.
-- Values do not change here, so a law is written as it reads.
module Main (main) where

import Data.Aeson
import Data.Aeson.Types (Parser)
import qualified Data.ByteString.Lazy as Bytes
import Data.Char (isAlphaNum, toLower, toUpper)
import Data.List (intercalate, nub)
import Data.Maybe (fromMaybe)
import System.Environment (getArgs)
import System.Exit (die)
import System.IO (hSetEncoding, stdout, utf8)

data Spec = Spec {specName :: String, types :: [String], ops :: [Op], laws :: [Law]}

data Op = Op {opName :: String, takes :: [String], gives :: String}

data Law = Law
  { lawName :: String
  , forAlls :: [(String, String)]
  , conditions :: [Condition]
  , equal :: (Term, Term)
  , happens :: [Condition]
  }

data Condition = Same Term Term | Different Term Term

data Term = Name String | Count Integer | Truth Bool | Apply String [Term]

instance FromJSON Spec where
  parseJSON = withObject "specification" $ \o -> do
    version <- o .: "capitolato"
    if version /= (1 :: Int)
      then fail ("version " <> show version <> " is not known")
      else Spec <$> o .: "specifica" <*> o .: "tipi" <*> o .: "operazioni" <*> o .: "leggi"

instance FromJSON Op where
  parseJSON = withObject "operation" $ \o -> Op <$> o .: "op" <*> o .: "prende" <*> o .: "dà"

instance FromJSON Law where
  parseJSON = withObject "law" $ \o ->
    Law <$> o .: "legge" <*> o .: "per-ogni" <*> o .: "se" <*> o .: "uguali" <*> o .: "deve-capitare"

instance FromJSON Condition where
  parseJSON = withObject "condition" $ \o ->
    (o .:? "uguali" :: Parser (Maybe (Term, Term))) >>= \case
      Just (a, b) -> pure (Same a b)
      Nothing -> uncurry Different <$> o .: "diversi"

instance FromJSON Term where
  parseJSON = withObject "term" $ \o -> do
    name <- o .:? "nome"
    value <- o .:? "valore"
    case (name, value) of
      (Just it, _) -> pure (Name it)
      (_, Just (Bool it)) -> pure (Truth it)
      (_, Just it) -> Count <$> parseJSON it
      _ -> Apply <$> o .: "op" <*> o .: "di"

main :: IO ()
main = do
  arguments <- getArgs
  let name = case arguments of
        [it] -> it
        _ -> "Leggi"
  hSetEncoding stdout utf8
  Bytes.getContents >>= either die (putStr . module_ name) . eitherDecode

-- | How often what has to happen does, in a hundred.  Once in all may be by chance.
enough :: Int
enough = 5

module_ :: String -> Spec -> String
module_ name spec =
  unlines $
    [ "{-# LANGUAGE OverloadedStrings #-}"
    , ""
    , "-- Generato da " <> specName spec <> ". Non si cambia a mano."
    , "module " <> name <> " (Fornito (..), prova) where"
    , ""
    , "import Hedgehog"
    , ""
    , "-- | Lega le parole di " <> specName spec <> " al modello, e dal modello pesca i casi."
    , "data " <> unwords ("Fornito" : map variable (types spec)) <> " = Fornito"
    ]
      <> fields (map operation (ops spec) <> map drawn (cases spec))
      <> [ ""
         , "-- | Ogni legge di " <> specName spec <> "."
         , "prova :: " <> context spec <> fornito spec <> " -> Group"
         , "prova f ="
         , "  Group"
         , "    " <> show' (specName spec)
         ]
      <> zipWith
        (\open law -> "    " <> open <> " (" <> show' (lawName law) <> ", " <> variable (lawName law) <> " f)")
        ("[" : repeat ",")
        (laws spec)
      <> ["    ]"]
      <> concatMap (writeLaw spec) (laws spec)
  where
    operation op = (variable (opName op), intercalate " -> " (map (type_ spec) (takes op <> [gives op])))
    drawn (it, of_) = (it, "Gen " <> type_ spec of_)
    fields its = zipWith (\open (it, of_) -> "  " <> open <> " " <> it <> " :: " <> of_) ("{" : repeat ",") its <> ["  }"]

writeLaw :: Spec -> Law -> [String]
writeLaw spec law =
  [ ""
  , variable (lawName law) <> " :: " <> context spec <> fornito spec <> " -> Property"
  , variable (lawName law) <> " f = property $ do"
  ]
    <> ["  " <> variable it <> " <- forAll (" <> caseOf spec (it, of_) <> " f)" | (it, of_) <- used law]
    <> ["  if " <> condition it <> " then pure () else discard" | it <- conditions law]
    <> [ "  cover " <> show enough <> " " <> show' (condition it) <> " (" <> condition it <> ")"
       | it <- happens law
       ]
    <> ["  " <> term a <> " === " <> term b]
  where
    (a, b) = equal law

term :: Term -> String
term = \case
  Name name -> variable name
  Count number -> show number
  Truth truth -> show truth
  Apply "+" [a, b] -> term a <> " + " <> term b
  Apply op of_ -> unwords (variable op : "f" : map inside of_)
  where
    inside it@(Apply _ _) = "(" <> term it <> ")"
    inside it = term it

condition :: Condition -> String
condition = \case
  Same it (Truth True) -> term it
  Same it (Truth False) -> "not (" <> term it <> ")"
  Same a b -> term a <> " == " <> term b
  Different a b -> term a <> " /= " <> term b

-- | What the types have to have: to be shown, and, those that a law compares, to be equal.
context :: Spec -> String
context spec = case concatMap has (types spec) of
  [] -> ""
  its -> "(" <> intercalate ", " its <> ") => "
  where
    has it = ["Eq " <> variable it | it `elem` compared] <> ["Show " <> variable it]
    compared =
      concat
        [ typeOf law (fst (equal law)) : [typeOf law (left it) | it <- conditions law <> happens law]
        | law <- laws spec
        ]
    left = \case
      Same it _ -> it
      Different it _ -> it
    typeOf law = \case
      Name name -> fromMaybe "" (lookup name (forAlls law))
      Apply name _ -> concat [gives op | op <- ops spec, opName op == name]
      _ -> ""

fornito :: Spec -> String
fornito spec = unwords ("Fornito" : map variable (types spec))

type_ :: Spec -> String -> String
type_ spec it
  | it `elem` types spec = variable it
  | it == "Nat" = "Int"
  | otherwise = it

-- | What the project draws: one for a type of the model, and one for each name of another type.
cases :: Spec -> [(String, String)]
cases spec = nub [(caseOf spec it, snd it) | law <- laws spec, it <- used law]

caseOf :: Spec -> (String, String) -> String
caseOf spec (name, of_) = "caso" <> camel (if of_ `elem` types spec then of_ else name)

-- | The cases of a law that it names again.
used :: Law -> [(String, String)]
used law = [it | it <- forAlls law, any (uses (fst it)) terms]
  where
    terms = fst (equal law) : snd (equal law) : concatMap both (conditions law <> happens law)
    both = \case
      Same a b -> [a, b]
      Different a b -> [a, b]
    uses name = \case
      Name it -> it == name
      Apply _ of_ -> any (uses name) of_
      _ -> False

-- | A name of the specification as one of Haskell, that is not one of its words, nor one used here.
variable :: String -> String
variable name
  | word `elem` reserved = word <> "'"
  | otherwise = word
  where
    word = case camel name of
      first : rest -> toLower first : rest
      [] -> []
    reserved =
      words "case class data default deriving do else foreign if import in infix infixl infixr"
        <> words "instance let module newtype of then type where f prova property forAll cover discard not pure"

camel :: String -> String
camel = go True
  where
    go _ [] = []
    go up (letter : rest)
      | not (isAlphaNum letter) = go True rest
      | up = toUpper letter : go False rest
      | otherwise = letter : go False rest

-- | A text as one of Haskell, with its letters as they are.
show' :: String -> String
show' text = "\"" <> concatMap (\it -> if it `elem` ("\"\\" :: String) then ['\\', it] else [it]) text <> "\""
