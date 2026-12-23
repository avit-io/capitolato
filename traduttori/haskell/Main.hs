{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Writes, from the data of a specification on stdin, a module of laws for Hedgehog.
--
-- > capitolato scorta.capitolato | runghc Main.hs Leggi > Leggi.hs
--
-- What it writes knows no type of the project: a type of the specification is a type variable.
-- Values do not change here, so a law is written as it reads.
--
-- What a law says of every case at its beginning, Hedgehog draws.  Where it says inside that there
-- is something, or says something of every one, that is looked for in the world of its type: the
-- cases of that type, and the values that the project lists.  Who makes the model knows which
-- values there are, and the more of them it lists, the more the test says.  A type has one world
-- in a law, so what is looked for twice is looked for in the same place.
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

-- | The cases, the conditions, and the end.
data Law = Law
  { lawName :: String
  , forAlls :: [(String, String)]
  , conditions :: [Formula]
  , end :: Formula
  }

-- | What is true or false of the names that are bound around it.
data Formula
  = Same Term Term
  | Different Term Term
  | Not Formula
  | If [Formula] Formula
  | Every [(String, String)] Formula
  | Some [(String, String)] Formula
  | And [Formula]
  | Or [Formula]
  | Sure Bool

data Term = Name String | Count Integer | Truth Bool | Apply String [Term]

instance FromJSON Spec where
  parseJSON = withObject "specification" $ \o -> do
    version <- o .: "capitolato"
    if version `notElem` [1, 2 :: Int]
      then fail ("version " <> show version <> " is not known")
      else Spec <$> o .: "specifica" <*> o .: "tipi" <*> o .: "operazioni" <*> o .: "leggi"

instance FromJSON Op where
  parseJSON = withObject "operation" $ \o -> Op <$> o .: "op" <*> o .: "prende" <*> o .: "dà"

instance FromJSON Law where
  parseJSON = withObject "law" $ \o ->
    Law <$> o .: "legge" <*> o .: "per-ogni" <*> o .: "se" <*> ending o

instance FromJSON Formula where
  parseJSON = withObject "what a law says" $ \o -> do
    then_ <- o .:? "allora"
    every <- o .:? "per-ogni"
    case (then_, every) of
      (Just it, _) -> If <$> o .: "se" <*> pure it
      (_, Just names) -> Every names <$> o .: "vale"
      _ -> ending o

-- | What is said that is not of every case, nor under a condition: so can a law end.
ending :: Object -> Parser Formula
ending o =
  asum
    [ uncurry Same <$> o .: "uguali"
    , uncurry Different <$> o .: "diversi"
    , Not <$> o .: "non"
    , Some <$> o .: "esiste" <*> o .: "vale"
    , And <$> o .: "e"
    , Or <$> o .: "o"
    , Sure <$> o .: "vero"
    ]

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
    ]
      <> [ "-- Dove una legge cerca fra i valori di un tipo, sono quelli che il modello elenca: tutti, se può."
         | not (null lists)
         ]
      <> ["data " <> unwords ("Fornito" : map variable (types spec)) <> " = Fornito"]
      <> fields (map operation (ops spec) <> map drawn (cases spec) <> map listed lists)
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
    listed (it, of_) = (it, "[" <> type_ spec of_ <> "]")
    fields its = zipWith (\open (it, of_) -> "  " <> open <> " " <> it <> " :: " <> of_) ("{" : repeat ",") its <> ["  }"]
    lists = nub [(it, snd binder) | law <- laws spec, binder <- sought law, Just it <- [listOf spec binder]]

writeLaw :: Spec -> Law -> [String]
writeLaw spec law =
  [ ""
  , variable (lawName law) <> " :: " <> context spec <> fornito spec <> " -> Property"
  , variable (lawName law) <> " f = " <> once <> "withDiscards " <> show discards <> " . property $ do"
  ]
    <> ["  " <> variable it <> " <- forAll (" <> caseOf spec (it, of_) <> " f)" | (it, of_) <- used law]
    <> ["  let " <> world of_ <> " = " <> intercalate " <> " (members of_) | of_ <- nub (map snd (sought law))]
    <> ["  if " <> holds law it <> " then pure () else discard" | it <- conditions law]
    <> close
  where
    -- With no case to draw, there is one thing to try, and what is found is one.
    once = if null (used law) then "withTests 1 . " else ""
    close = case end law of
      Same a b -> ["  " <> term a <> " === " <> term b]
      Different a b -> ["  " <> term a <> " /== " <> term b]
      -- What there is, and is found, is shown: it is what proves the law.
      it
        | (names@(_ : _), rest) <- found law it ->
            [ "  case [" <> tuple (map fst names) <> " | "
                <> intercalate ", " (map from names <> [holds law rest])
                <> "] of"
            , "    [] -> failure"
            , "    trovato : _ -> " <> (if null (used law) then "collect" else "annotateShow") <> " trovato"
            ]
      it -> ["  assert (" <> holds law it <> ")"]
    from (name, of_) = variable name <> " <- " <> world of_
    tuple = \case
      [name] -> variable name
      names -> "(" <> intercalate ", " (map variable names) <> ")"
    -- The world of a type: the cases of that type, and the values that the project lists for it.
    -- Of what is true or false there are two, and nobody has to list them.
    members "Bool" = ["[False, True]"]
    members of_ =
      ["[" <> intercalate ", " (map (variable . fst) its) <> "]" | let its = of' of_ (used law), not (null its)]
        <> nub [it <> " f" | binder <- of' of_ (sought law), Just it <- [listOf spec binder]]
    of' of_ = filter ((== of_) . snd)

-- | What a law says that there is at the beginning of what is left, that it names again, and
-- the rest.
found :: Law -> Formula -> ([(String, String)], Formula)
found law = \case
  Some names it
    | all (flip elem (map fst (sought law)) . fst) names ->
        let (more, rest) = found law it in (names <> more, rest)
  it -> ([], it)

-- | Where the project lists the values among which something is looked for: one list for a type
-- of the model, and one for each name of another type, as for the cases.  None for Bool.
listOf :: Spec -> (String, String) -> Maybe String
listOf spec (name, of_)
  | of_ == "Bool" = Nothing
  | otherwise = Just ("ogni" <> camel (if of_ `elem` types spec then of_ else name))

-- | The name of the world of a type: all the values of that type that a law is tried with.
world :: String -> String
world of_ = "mondo_" <> camel of_

-- | That something holds, as a truth of Haskell.  What is said of every one, and what there is,
-- are looked for in the world of their type; of what is never named again there is nothing to
-- look for.
holds :: Law -> Formula -> String
holds law = \case
  Same it (Truth True) -> term it
  Same it (Truth False) -> "not (" <> term it <> ")"
  Same a b -> term a <> " == " <> term b
  Different a b -> term a <> " /= " <> term b
  Not it -> "not (" <> holds law it <> ")"
  If held it -> "(not (" <> intercalate " && " (map inside held) <> ") || " <> inside it <> ")"
  Every names it -> foldr (over "all") (inside it) names
  Some names it -> foldr (over "any") (inside it) names
  And its -> intercalate " && " (map inside its)
  Or its -> intercalate " || " (map inside its)
  Sure it -> show it
  where
    inside it = "(" <> holds law it <> ")"
    over which (name, of_) rest
      | name `elem` map fst (sought law) =
          "(" <> which <> " (\\" <> variable name <> " -> " <> rest <> ") " <> world of_ <> ")"
      | otherwise = rest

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

-- | What the types have to have: to be shown, and, those that a law compares, to be equal.
context :: Spec -> String
context spec = case concatMap has (types spec) of
  [] -> ""
  its -> "(" <> intercalate ", " its <> ") => "
  where
    has it = ["Eq " <> variable it | it `elem` compared] <> ["Show " <> variable it]
    compared = [typeOf law a | law <- laws spec, (a, _) <- concatMap sides (end law : conditions law)]
    typeOf law = \case
      Name name -> fromMaybe "" (lookup name (bound law))
      Apply name _ -> concat [gives op | op <- ops spec, opName op == name]
      _ -> ""

-- | The pairs of things that a formula compares.
sides :: Formula -> [(Term, Term)]
sides = \case
  Same a b -> [(a, b)]
  Different a b -> [(a, b)]
  Not it -> sides it
  If held it -> concatMap sides (it : held)
  Every _ it -> sides it
  Some _ it -> sides it
  And its -> concatMap sides its
  Or its -> concatMap sides its
  Sure _ -> []

-- | The names that a formula binds, each with its type.
binds :: Formula -> [(String, String)]
binds = \case
  Not it -> binds it
  If held it -> concatMap binds (held <> [it])
  Every names it -> names <> binds it
  Some names it -> names <> binds it
  And its -> concatMap binds its
  Or its -> concatMap binds its
  _ -> []

-- | Every name that a law binds: its cases, and those inside what it says.
bound :: Law -> [(String, String)]
bound law = forAlls law <> concatMap binds (conditions law <> [end law])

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
used law = filter (named law . fst) (forAlls law)

-- | What a law looks for in the world of its type: the names it binds inside, and names again.
sought :: Law -> [(String, String)]
sought law = filter (named law . fst) (concatMap binds (conditions law <> [end law]))

-- | Whether a law names again, in what it says, something that it binds.
named :: Law -> String -> Bool
named law name = any uses (concat [[a, b] | (a, b) <- concatMap sides (end law : conditions law)])
  where
    uses = \case
      Name it -> it == name
      Apply _ of_ -> any uses of_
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
        <> words "f prova trovato property withDiscards withTests forAll discard annotateShow"
        <> words "collect"
        <> words "assert failure all any not pure"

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
