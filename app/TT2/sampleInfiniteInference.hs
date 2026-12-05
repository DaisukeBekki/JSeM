{-# OPTIONS -Wall #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Draws inferences of a given depth uniformly at random (without replacement) and prints them as JSeM XML.
-- | Usage: stack run sampleInf -- [--violations V,V,...] [--each] DEPTH COUNT SEED [OUTPUT.xml]
-- |   e.g. stack run sampleInf -- 3 100 2026 level3.seed2026.xml
-- |        stack run sampleInf -- --violations NoSide,SubjectSide,ObjectSide,BothSides --each 3 25 2026 level3.violations.seed2026.xml
-- | Without OUTPUT.xml, it prints to stdout.  The same arguments always give the same data.
-- | Without --violations, the problems are YES (NoSide) and UNKNOWN (BothSides), as before.
-- | With --violations, only the given violations are drawn, and each problem has its violation
-- | added to the phenomena (the premise, hypothesis and answer are the same).
-- | With --each, COUNT problems are drawn for each violation in turn (the seed is SEED + its position).

import qualified System.Environment as E -- base
import qualified System.Exit as X        -- base
import qualified System.IO as S          -- base
import qualified Data.Text as T          -- text
import qualified Data.Text.IO as T       -- text
import Control.Monad (when, forM_)       -- base
import Text.Read (readMaybe)             -- base
import TuringTest2.InfiniteInference (jsemHeader, jsemFooter, inference2jsem, inference2jsemWithViolation, Violation(..), sampleInfOfWith, samplingIsUniform, int2nat) -- jsem

usage :: String
usage = "Usage: sampleInf [--violations NoSide,SubjectSide,ObjectSide,BothSides] [--each] DEPTH COUNT SEED [OUTPUT.xml]"

data Options = Options { violations :: Maybe [Violation], each :: Bool }

parseOptions :: [String] -> Options -> Either String (Options, [String])
parseOptions ("--violations":vs:rest) o = case mapM readMaybe (splitComma vs) of
  Just v@(_:_) -> parseOptions rest o { violations = Just v }
  _ -> Left $ "Unknown violations: " ++ vs
parseOptions ("--each":rest) o = parseOptions rest o { each = True }
parseOptions rest o = Right (o, rest)

splitComma :: String -> [String]
splitComma = map T.unpack . T.splitOn "," . T.pack

main :: IO ()
main = do
  args <- E.getArgs
  (opts, positional) <- either X.die return $ parseOptions args (Options Nothing False)
  (depth, count, seed, output) <- case positional of
    [d, c, s]    -> return (read d, read c, read s, Nothing)
    [d, c, s, o] -> return (read d, read c, read s, Just o)
    _ -> X.die usage
  when (each opts && violations opts == Nothing) $ X.die "--each needs --violations"
  if samplingIsUniform
    then return ()
    else S.hPutStrLn S.stderr "Warning: the relations are not functional, so the draws are not uniform."
  let vs = maybe [NoSide, BothSides] id (violations opts)
      groups
        | each opts = [ (show v, take count $ sampleInfOfWith [v] (seed + i) (int2nat depth)) | (i, v) <- zip [0..] vs ]
        | otherwise = [ ("all", take count $ sampleInfOfWith vs seed (int2nat depth)) ]
      toXML = maybe inference2jsem (const inference2jsemWithViolation) (violations opts)
      write h = do
        T.hPutStrLn h jsemHeader
        forM_ groups $ \(_, dataset) -> mapM_ (T.hPutStrLn h . toXML) dataset
        T.hPutStrLn h jsemFooter
  case output of
    Nothing -> write S.stdout
    Just path -> S.withFile path S.WriteMode write
  forM_ groups $ \(name, dataset) -> do
    let n = length dataset
    when (n < count) $
      S.hPutStrLn S.stderr $ "Warning: depth " ++ show depth ++ " has only " ++ show n ++ " inferences (" ++ name ++ "); printed them all."
