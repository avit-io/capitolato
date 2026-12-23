{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Writes, from the data of a specification on stdin, a module of laws for Hedgehog.
--
-- > capitolato scorta.capitolato | runghc Main.hs Leggi > Leggi.hs
--
-- What it writes knows no type of the project: a type of the specification is a type variable.
-- Values do not change here, so a law is written as it reads.
--
-- What a law says that there is, the project gives, from what the law has already.  Nobody looks
-- for it: the test asks for it, and tries it.
module Main (main) where

import Data.Aeson
import Data.Aeson.Types (Parser)
import qualified Data.ByteString.Lazy as Bytes
import Data.Char (isAlphaNum, toLower, toUpper)
import Data.Foldable (asum)
import Data.List (intercalate, nub)
import Data.Maybe (fromMaybe)
import System.Environment (getArgs)
import System.Exit (die)
import System.IO (hSetEncoding, stdout, utf8)

data Spec = Spec {specName :: String, types :: [String], ops :: [Op], laws :: [Law]}

data Op = Op {opName :: String, takes :: [String], gives :: String}

-- | One thing to try: its claim can say more than one, and then each has a number.
data Law = Law
  { lawName :: String
  , part :: Maybe Int
  , forAlls :: [(String, String)]
  , conditions :: [Formula]
  , givens :: [Given]
  , end :: Formula
  }

-- | What the project gives, from other names, after so many conditions.  It is what the law says
-- that there is; or, if against, one of which it is not true what the law supposes of every one.
data Given = Given
  { givenName :: String
  , givenType :: String
  , against :: Bool
  , from :: [String]
  , after :: Int
  }

data Formula
  = Same Term Term
  | Different Term Term
  | Not Formula
  | When [Formula] Formula
  | And [Formula]
  | Or [Formula]
  | Sure Bool

data Term = Name String | Count Integer | Truth Bool | List [Term] | Apply String [Term]

instance FromJSON Spec where
  parseJSON = withObject "specification" $ \o -> do
    version <- o .: "capitolato"
    if version `notElem` [1, 2 :: Int]
      then fail ("version " <> show version <> " is not known")
      else Spec <$> o .: "specifica" <*> o .: "tipi" <*> o .: "operazioni" <*> o .: "leggi"

instance FromJSON Op where
  parseJSON = withObject "operation" $ \o ->
    Op <$> o .: "op" <*> (mapM typed =<< o .: "prende") <*> (typed =<< o .: "dà")

-- | A type: a name of the specification, in brackets if it is a list of them.
typed :: Value -> Parser String
typed = \case
  Object o -> (\it -> "[" <> it <> "]") <$> (typed =<< o .: "lista")
  it -> parseJSON it

instance FromJSON Law where
  parseJSON = withObject "law" $ \o ->
    Law
      <$> o .: "legge"
      <*> o .:? "parte"
      <*> (mapM (\(name, of_) -> (,) name <$> typed of_) =<< o .: "per-ogni")
      <*> o .: "se"
      <*> o .:? "dati" .!= []
      <*> formula o

instance FromJSON Given where
  parseJSON = withObject "what is given" $ \o ->
    Given <$> o .: "dato" <*> (typed =<< o .: "tipo") <*> o .: "smentisce" <*> o .: "da" <*> o .: "dopo"

instance FromJSON Formula where
  parseJSON = withObject "what a law says" formula

formula :: Object -> Parser Formula
formula o =
  asum
    [ uncurry Same <$> o .: "uguali"
    , uncurry Different <$> o .: "diversi"
    , Not <$> o .: "non"
    , When <$> o .: "se" <*> o .: "allora"
    , And <$> o .: "e"
    , Or <$> o .: "o"
    , Sure <$> o .: "vero"
    ]

instance FromJSON Term where
  parseJSON = withObject "term" $ \o -> do
    name <- o .:? "nome"
    value <- o .:? "valore"
    list <- o .:? "lista"
    case (name, value, list) of
      (Just it, _, _) -> pure (Name it)
      (_, Just (Bool it), _) -> pure (Truth it)
      (_, Just it, _) -> Count <$> parseJSON it
      (_, _, Just its) -> pure (List its)
      _ -> Apply <$> o .: "op" <*> o .: "di"

main :: IO ()
main = do
  arguments <- getArgs
  let name = case arguments of
        [it] -> it
        _ -> "Leggi"
  hSetEncoding stdout utf8
  Bytes.getContents >>= either die (putStr . module_ name) . eitherDecode

-- | How many cases Hedgehog discards before it gives up, for the hundred it tries: the conditions
-- of a law have to hold once in twenty.  So a law is not green because nothing was tried.
discards :: Int
discards = 1900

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
      <> fields (map operation (ops spec) <> map drawn (cases spec) <> givenFields)
      <> [ ""
         , "-- | Ogni legge di " <> specName spec <> "."
         , "prova :: " <> context spec <> fornito spec <> " -> Group"
         , "prova f ="
         , "  Group"
         , "    " <> show' (specName spec)
         ]
      <> zipWith
        (\open law -> "    " <> open <> " (" <> show' (title law) <> ", " <> variable (title law) <> " f)")
        ("[" : repeat ",")
        (laws spec)
      <> ["    ]"]
      <> concatMap (writeLaw spec) (laws spec)
  where
    operation op = (variable (opName op), intercalate " -> " (map (type_ spec) (takes op <> [gives op])))
    drawn (it, of_) = (it, "Gen " <> type_ spec of_)
    fields its = concat (zipWith field ("{" : repeat ",") its) <> ["  }"]
    field open (it, of_) = ("  " <> open <> " " <> it <> " :: " <> of_) : ["    -- ^ " <> said | Just said <- [lookup it asked]]
    givenFields = nub [(gives' law it, intercalate " -> " (map (type_ spec) (map (typeOfName law) (from it) <> [givenType it]))) | law <- laws spec, it <- givens law]
    asked = [(gives' law it, asks law it) | law <- laws spec, it <- givens law]
    typeOfName law it = fromMaybe "" (lookup it (bound law))

writeLaw :: Spec -> Law -> [String]
writeLaw spec law =
  [ ""
  , variable (title law) <> " :: " <> context spec <> fornito spec <> " -> Property"
  , variable (title law) <> " f = withDiscards " <> show discards <> " . property $ do"
  ]
    <> ["  " <> variable it <> " <- forAll (" <> caseOf spec (it, of_) <> " f)" | (it, of_) <- used law]
    <> steps 0 (conditions law) (givens law)
    <> [ "  " <> case end law of
           Same a b -> term a <> " === " <> term b
           Different a b -> term a <> " /== " <> term b
           it -> "assert (" <> holds it <> ")"
       ]
  where
    speaks it = "  if " <> holds it <> " then pure () else discard"
    steps _ left [] = map speaks left
    steps tried left (it : others) =
      let (before, rest) = splitAt (after it - tried) left
       in map speaks before
            -- If giving it is an error, it is this law that does not hold.
            <> [ "  " <> variable (givenName it) <> " <- eval (" <> unwords (gives' law it : "f" : map variable (from it)) <> ")"
               , "  annotateShow " <> variable (givenName it)
               ]
            <> steps (after it) rest others

-- | The name of a law, with its part.
title :: Law -> String
title law = lawName law <> maybe "" (("/" <>) . show) (part law)

-- | What the project gives something with: the same for every part of a law.
gives' :: Law -> Given -> String
gives' law it = variable (givenName it <> "-" <> lawName law)

-- | What is given, for who has to give it.
asks :: Law -> Given -> String
asks law it
  | against it = "«" <> lawName law <> "» suppone qualcosa di ogni " <> givenName it <> ": qui, uno di cui non è vero, se c'è."
  | otherwise = "«" <> lawName law <> "» dice che c'è: " <> givenName it <> "."

term :: Term -> String
term = \case
  Name name -> variable name
  Count number -> show number
  Truth truth -> show truth
  List its -> "[" <> intercalate ", " (map term its) <> "]"
  Apply "+" [a, b] -> term a <> " + " <> term b
  Apply "++" [a, b] -> term a <> " <> " <> term b
  Apply "length" [it] -> "length " <> inside it
  Apply op of_ -> unwords (variable op : "f" : map inside of_)
  where
    inside it@(Apply _ _) = "(" <> term it <> ")"
    inside it = term it

-- | That something holds, as a truth of Haskell.
holds :: Formula -> String
holds = \case
  Same it (Truth True) -> term it
  Same it (Truth False) -> "not (" <> term it <> ")"
  Same a b -> term a <> " == " <> term b
  Different a b -> term a <> " /= " <> term b
  Not it -> "not (" <> holds it <> ")"
  When its it -> "not (" <> intercalate " && " (map inside its) <> ") || " <> inside it
  And its -> intercalate " && " (map inside its)
  Or its -> intercalate " || " (map inside its)
  Sure it -> show it
  where
    inside it = "(" <> holds it <> ")"

-- | The pairs of things that a formula compares.
sides :: Formula -> [(Term, Term)]
sides = \case
  Same a b -> [(a, b)]
  Different a b -> [(a, b)]
  Not it -> sides it
  When its it -> concatMap sides (it : its)
  And its -> concatMap sides its
  Or its -> concatMap sides its
  Sure _ -> []

-- | The names of a law, each with its type: its cases, and what is given.
bound :: Law -> [(String, String)]
bound law = forAlls law <> [(givenName it, givenType it) | it <- givens law]

-- | What the types have to have: to be shown, and, those that a law compares, to be equal.
context :: Spec -> String
context spec = case concatMap has (types spec) of
  [] -> ""
  its -> "(" <> intercalate ", " its <> ") => "
  where
    has it = ["Eq " <> variable it | it `elem` map inmost compared] <> ["Show " <> variable it]
    compared = [typeOf law it | law <- laws spec, (a, b) <- concatMap sides (end law : conditions law), it <- [a, b]]
    inmost = filter (`notElem` ("[]" :: String))
    typeOf law = \case
      Name name -> fromMaybe "" (lookup name (bound law))
      List its -> case filter (not . null) (map (typeOf law) its) of
        of_ : _ -> "[" <> of_ <> "]"
        [] -> ""
      Apply "++" [a, b] -> case typeOf law a of
        "" -> typeOf law b
        of_ -> of_
      Apply name _ -> concat [gives op | op <- ops spec, opName op == name]
      _ -> ""

fornito :: Spec -> String
fornito spec = unwords ("Fornito" : map variable (types spec))

type_ :: Spec -> String -> String
type_ spec it
  | '[' : inside <- it = "[" <> type_ spec (init inside) <> "]"
  | it `elem` types spec = variable it
  | it == "Nat" = "Int"
  | otherwise = it

-- | What the project draws: one for a type of the model, and one for each name of another type.
cases :: Spec -> [(String, String)]
cases spec = nub [(caseOf spec it, snd it) | law <- laws spec, it <- used law]

caseOf :: Spec -> (String, String) -> String
caseOf spec (name, of_) = "caso" <> camel (if of_ `elem` types spec then of_ else name)

-- | The cases of a law that it names again: in what it says, or to have something given.
used :: Law -> [(String, String)]
used law = [it | it <- forAlls law, fst it `elem` concatMap from (givens law) || any (uses (fst it)) terms]
  where
    terms = concat [[a, b] | (a, b) <- concatMap sides (end law : conditions law)]
    uses name = \case
      Name it -> it == name
      Apply _ of_ -> any (uses name) of_
      List its -> any (uses name) its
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
        <> words "instance let module newtype of then type where"
        <> words "f prova property withDiscards forAll discard annotateShow assert eval length not pure"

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
