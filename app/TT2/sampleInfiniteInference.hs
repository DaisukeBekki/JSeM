{-# OPTIONS -Wall #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Draws inferences of a given depth uniformly at random (without replacement) and prints them as JSeM XML.
-- | Usage: stack run sampleInf -- DEPTH COUNT SEED [OUTPUT.xml]
-- |   e.g. stack run sampleInf -- 3 100 2026 level3.seed2026.xml
-- | Without OUTPUT.xml, it prints to stdout.  The same DEPTH, COUNT and SEED always give the same data.

import qualified System.Environment as E -- base
import qualified System.Exit as X        -- base
import qualified System.IO as S          -- base
import qualified Data.Text.IO as T       -- text
import TuringTest2.InfiniteInference (jsemHeader, jsemFooter, inference2jsem, sampleInfOf, samplingIsUniform, int2nat) -- jsem

main :: IO ()
main = do
  args <- E.getArgs
  (depth, count, seed, output) <- case args of
    [d, c, s]    -> return (read d, read c, read s, Nothing)
    [d, c, s, o] -> return (read d, read c, read s, Just o)
    _ -> X.die "Usage: sampleInf DEPTH COUNT SEED [OUTPUT.xml]"
  if samplingIsUniform
    then return ()
    else S.hPutStrLn S.stderr "Warning: the relations are not functional, so the draws are not uniform."
  let dataset = take count $ sampleInfOf seed (int2nat depth)
      write h = do
        T.hPutStrLn h jsemHeader
        mapM_ (T.hPutStrLn h . inference2jsem) dataset
        T.hPutStrLn h jsemFooter
  case output of
    Nothing -> write S.stdout
    Just path -> S.withFile path S.WriteMode write
  let n = length dataset
  if n < count
    then S.hPutStrLn S.stderr $ "Warning: depth " ++ show depth ++ " has only " ++ show n ++ " inferences; printed them all."
    else return ()
