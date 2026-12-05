{-|
Module      : TuringTest2.InfiniteInference
Copyright   : (c) Daisuke Bekki, 2026
Licence     : All right reserved
Maintainer  : Daisuke Bekki <bekki@is.ocha.ac.jp>
Stability   : beta
-}

module TuringTest2.InfiniteInference (
  jsemHeader, 
  jsemFooter, 
  inference2jsem, 
  inference2prompt,
  nat2int,
  int2nat,
  inference2jsemWithViolation,
  Violation(..),
  infOf,
  sampleInfOf,
  sampleInfOfWith,
  samplingIsUniform
  ) where

import Data.Char (toUpper) -- base
import Data.List (nub)     -- base
import qualified Data.Text    as T -- text
import Control.Monad (guard) -- base
import qualified Data.Set as Set -- containers
import System.Random (mkStdGen, StdGen) -- random
import TuringTest2.Choice (MonadChoice(..), Sampler, draw) -- jsem
import Data.Nat -- natsi
import JSeM as J -- jsem

data CommonNoun = HOUSE | MALT | RAT | CAT | DOG | COW | MAIDEN | MAN | PRIEST | COCK | CORN | FARMER deriving (Eq, Show)

cn2text :: CommonNoun -> T.Text
cn2text c = case c of
  HOUSE -> "house"
  MALT -> "malt"
  RAT -> "rat"
  CAT -> "cat"
  DOG -> "dog"
  COW -> "cow"
  MAIDEN -> "maiden"
  MAN -> "man"
  PRIEST -> "priest"
  COCK -> "cock"
  CORN -> "kernel of corn"
  FARMER -> "farmer"

type Token = T.Text

-- relativise :: CommonNoun -> [Token] -> [Token]
-- relativise cn ts = (cn2text cn):("that"):ts

tokens2Text :: [Token] -> T.Text
tokens2Text tokens = 
  case T.uncons $ T.intercalate " " tokens of
    Nothing -> T.empty
    Just (c,t) -> T.snoc (T.cons (toUpper c) t) '.' -- | Capitalizing the first char, adding "."

data Subsumption = Subsumption {
  lv :: Nat
  , phenomenon :: T.Text
  , gapCN :: CommonNoun
  , subset :: [Token]
  , superset :: [Token]
  } deriving (Eq, Show)

-- | Which sides of an inference have the subsumption the wrong way round for their monotonicity
-- (so that the premise does not entail the conclusion by monotonicity on that side).
-- The label is YES only for 'NoSide'.  'infOf' gives 'NoSide' (YES) and 'BothSides' (UNKNOWN):
-- the UNKNOWN problem is the YES problem with the premise and the conclusion exchanged.
data Violation = NoSide | SubjectSide | ObjectSide | BothSides deriving (Eq, Show, Read, Enum, Bounded)

data Inference = Inference {
  lvl :: Nat
  , phenomena :: [T.Text]
  , label :: J.JSeMLabel
  , violation :: Violation
  , premise :: [Token]
  , conclusion :: [Token]
  } deriving (Eq, Show)

basicSubsumption :: [Subsumption]
basicSubsumption = [
  Subsumption {
    lv = Z
    , phenomenon = "Disjunction"
    , gapCN = DOG
    , subset    = ["chased John"]
    , superset = ["chased John or Mary"]
    },
  Subsumption {
    lv = Z
    , phenomenon = "Disjunction"
    , gapCN = CAT
    , subset    = ["loves John and Mary"]
    , superset = ["loves John"]
    },
  Subsumption {
    lv = Z
    , phenomenon = "Disjunction"
    , gapCN = MAIDEN
    , subset    = ["sings"]
    , superset = ["sings or dances"]
    },
  Subsumption {
    lv = Z
    , phenomenon = "Conjunction"
    , gapCN = MAIDEN
    , subset    = ["jogs and runs"]
    , superset = ["jogs"]
    }
  ]

data Rel = Rel {
  relName :: T.Text,
  sbjCN :: CommonNoun,
  objCN :: CommonNoun
  }

relations1 :: [Rel]
relations1 = [
  Rel "is inhabited by" HOUSE FARMER
  , Rel "lay in" MALT HOUSE
  , Rel "ate" RAT MALT
  , Rel "killed" CAT RAT
  , Rel "worried" DOG CAT
  , Rel "tossed" COW DOG
  , Rel "milked" MAIDEN COW
  , Rel "kissed" MAN MAIDEN
  , Rel "married" PRIEST MAN
  , Rel "waked" COCK PRIEST
  , Rel "kept" CORN COCK
  , Rel "sowed" FARMER CORN
  ]

relations2 :: [Rel]
relations2 = [
  Rel "sheltered" HOUSE FARMER
  , Rel "filled" MALT HOUSE
  , Rel "devoured" RAT MALT
  , Rel "cornered" CAT RAT
  , Rel "chased" DOG CAT
  , Rel "kicked" COW DOG
  , Rel "tended" MAIDEN COW
  , Rel "wooed" MAN MAIDEN
  , Rel "blessed" PRIEST MAN
  , Rel "startled" COCK PRIEST
  , Rel "attracted" CORN COCK
  , Rel "planted" FARMER CORN
  ]

data Monotonicity = Upward | Downward deriving (Eq, Show)
data Quantifier = Quantifier T.Text Monotonicity Monotonicity deriving (Eq, Show)

quantifiers :: [Quantifier]
quantifiers = [
  Quantifier   "every"     Downward Upward
  , Quantifier "some"      Upward   Upward
  , Quantifier "no"        Downward Downward
  , Quantifier "not every" Upward   Downward
  ]

-- | Subsumptions of depth n.  In the list monad, it enumerates them all; in 'Sampler', it draws one.
-- The relation is chosen among those whose object is the gap of the subsumption below
-- (the list monad gives the same results in the same order as choosing from all the
-- relations and then guarding on the object).
subsumption :: MonadChoice m => Nat -> [Rel] -> m Subsumption
subsumption Z _ = choose basicSubsumption
subsumption (S n) rels = do
  sub <- subsumption n rels
  rel <- choose [r | r <- rels, objCN r == gapCN sub]
  let o = objCN rel
  Quantifier qname left _ <- choose quantifiers
  let (subsetTokens, supersetTokens) = case left of
        Downward -> (superset sub, subset sub)
        Upward   -> (subset sub, superset sub)
  let subsetN   = (relName rel):qname:(cn2text o):("that"):subsetTokens
      supersetN = (relName rel):qname:(cn2text o):("that"):supersetTokens
  return $ Subsumption (S $ lv sub) (phenomenon sub) (sbjCN rel) subsetN supersetN 
  
-- | All the inferences of depth n, in a fixed order (lazily): YES ('NoSide') and UNKNOWN ('BothSides').
infOf :: Nat -> [Inference]
infOf = inferenceOf [NoSide, BothSides]

-- | The (premise, conclusion) of one side.  The premise entails the conclusion by monotonicity
-- when it has the subset in an upward position, or the superset in a downward one;
-- the other way round when the side is violated.
orient :: Monotonicity -> Bool -> Subsumption -> ([Token], [Token])
orient mono violated sub
  | (mono == Upward) /= violated = (subset sub, superset sub)
  | otherwise                    = (superset sub, subset sub)

-- | Inferences of depth n with one of the given violations.  In the list monad, it enumerates
-- them all; in 'Sampler', it draws one.  The subject side is in the left argument of the
-- quantifier, and the object side in the right one.
inferenceOf :: MonadChoice m => [Violation] -> Nat -> m Inference
inferenceOf violations n = do
  sbjS <- subsumption n relations1
  objS <- subsumption n relations2
  guard $ phenomenon sbjS /= phenomenon objS
  guard $ gapCN sbjS == gapCN objS 
  Quantifier qname left right <- choose quantifiers
  v <- choose violations
  let (sbjset1, sbjset2) = orient left  (v `elem` [SubjectSide, BothSides]) sbjS
      (objset1, objset2) = orient right (v `elem` [ObjectSide, BothSides]) objS
  return $ Inference 
             (lv sbjS) 
             [phenomenon sbjS,phenomenon objS] 
             (if v == NoSide then J.YES else J.UNKNOWN)
             v
             (qname:(cn2text $ gapCN sbjS):("that"):sbjset1 ++ objset1)
             (qname:(cn2text $ gapCN sbjS):("that"):sbjset2 ++ objset2)

-- | The draws by 'Sampler' are uniform over 'infOf' when the lengths of the lists chosen from
-- do not depend on the earlier choices.  The only list whose length could vary is that of the
-- relations whose object is a given noun: it holds when each noun is the object of the same
-- number of relations (here, exactly one) in each set of relations.
samplingIsUniform :: Bool
samplingIsUniform = all sameCount [relations1, relations2]
  where nouns = [HOUSE, MALT, RAT, CAT, DOG, COW, MAIDEN, MAN, PRIEST, COCK, CORN, FARMER]
        sameCount rels = case nub [length [r | r <- rels, objCN r == c] | c <- nouns] of
                           [_] -> True
                           _   -> False

-- | Distinct inferences of depth n drawn uniformly at random (without replacement), lazily,
-- from the seed.  The list ends early when 10,000 draws in a row are all duplicates,
-- which happens when the depth has fewer inferences than requested.
sampleInfOf :: Int -> Nat -> [Inference]
sampleInfOf = sampleInfOfWith [NoSide, BothSides]

-- | 'sampleInfOf' with the given violations (each drawn with the same probability).
sampleInfOfWith :: [Violation] -> Int -> Nat -> [Inference]
sampleInfOfWith violations seed n = go Set.empty (0::Int) (mkStdGen seed)
  where
    sampler = inferenceOf violations n :: Sampler Inference
    go :: Set.Set (T.Text, T.Text, String) -> Int -> StdGen -> [Inference]
    go seen dups g
      | dups >= 10000 = []
      | otherwise =
          let (inf, g') = draw sampler g
              key = (tokens2Text $ premise inf, tokens2Text $ conclusion inf, show $ label inf)
          in if Set.member key seen
               then go seen (dups + 1) g'
               else inf : go (Set.insert key seen) 0 g'

inference2jsem :: Inference -> T.Text
inference2jsem Inference{..} = T.concat [
  "<problem answer=\"",
  T.pack $ show label,
  "\" inference_type=\"entailment\" language=\"en\" phenomena=\"",
  T.intercalate ", " $ nub $ (T.concat ["level", T.pack $ show $ nat2int lvl]):phenomena,
  "\"><p idx=\"1\"><script>",
  tokens2Text premise,
  "</script></p><h><script>",
  tokens2Text conclusion,
  "</script></h></problem>"
  ]

-- | 'inference2jsem' with the violation added to the phenomena (e.g. "SubjectSide"), for analysis.
-- The problem shown to a model (premise, hypothesis, answer) is the same.
inference2jsemWithViolation :: Inference -> T.Text
inference2jsemWithViolation (Inference l ps lab v p c) = inference2jsem (Inference l (ps ++ [T.pack $ show v]) lab v p c)

inference2prompt :: Inference -> T.Text
inference2prompt Inference{..} = T.concat [
  -- "level",
  -- T.pack $ show $ nat2int lvl,
  "\n- inference:\n    premise: ",
  tokens2Text premise,
  "\n    hypothesis: ",
  tokens2Text conclusion,
  "\n    output:\n      reasoning:\n      label:"
  ]

jsemHeader :: T.Text
jsemHeader = "<?xml version=\"1.0\" encoding=\"utf-8\"?><!DOCTYPE jsem-dataset SYSTEM \"jsem.dtd\"><?xml-stylesheet type=\"text/xsl\" href=\"jsem.xsl\"?><jsem-dataset>"

jsemFooter :: T.Text
jsemFooter = "</jsem-dataset>"

nat2int :: Nat -> Int
nat2int Z = 0
nat2int (S n) = (nat2int n) + 1

int2nat :: Int -> Nat
int2nat n 
  | n > 0  = S $ int2nat $ n-1
  | otherwise = Z

