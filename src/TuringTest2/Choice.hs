{-|
Module      : TuringTest2.Choice
Copyright   : (c) Daisuke Bekki, 2026
Licence     : All right reserved
Maintainer  : Daisuke Bekki <bekki@is.ocha.ac.jp>
Stability   : beta

Non-deterministic choice that can be run either exhaustively (the list monad)
or randomly (the 'Sampler' monad).  A generator written against 'MonadChoice'
enumerates all its results in the list monad, and draws one of them in the
'Sampler' monad.

The sampler is a rejection sampler: a failed 'Control.Monad.guard' discards the
whole draw, which is then started again.  Each choice point picks uniformly from
its list, so a complete run of the generator is drawn with probability
\(\prod 1/|xs|\) over its choice points.  When the lengths of the lists do not
depend on the earlier choices, every run is equally likely, and the accepted
draws are uniform over the results of the list monad.
-}

module TuringTest2.Choice (
  MonadChoice(..),
  Sampler,
  draw
  ) where

import Control.Applicative (Alternative(..)) -- base
import Control.Monad (MonadPlus, ap, liftM) -- base
import System.Random (StdGen, uniformR)      -- random

-- | A monad with a choice from a list.  In the list monad, 'choose' is 'id'.
class MonadPlus m => MonadChoice m where
  choose :: [a] -> m a

instance MonadChoice [] where
  choose = id

-- | A random generator that may fail (by 'empty', e.g. a failed guard).
-- The random state advances even when a draw fails.
newtype Sampler a = Sampler { runSampler :: StdGen -> (Maybe a, StdGen) }

instance Functor Sampler where
  fmap = liftM

instance Applicative Sampler where
  pure x = Sampler $ \g -> (Just x, g)
  (<*>) = ap

instance Monad Sampler where
  Sampler m >>= f = Sampler $ \g -> case m g of
    (Nothing, g') -> (Nothing, g')
    (Just x, g')  -> runSampler (f x) g'

instance MonadFail Sampler where
  fail _ = empty

-- | 'empty' is a failed draw.  '<|>' tries the second sampler only when the first fails.
instance Alternative Sampler where
  empty = Sampler $ \g -> (Nothing, g)
  Sampler m <|> Sampler n = Sampler $ \g -> case m g of
    (Nothing, g') -> n g'
    success       -> success

instance MonadPlus Sampler

instance MonadChoice Sampler where
  choose [] = empty
  choose xs = Sampler $ \g ->
    let (i, g') = uniformR (0, length xs - 1) g
    in (Just (xs !! i), g')

-- | Draws one result, starting again after each failed draw.
-- It does not terminate when the sampler can never succeed.
draw :: Sampler a -> StdGen -> (a, StdGen)
draw s g = case runSampler s g of
  (Just x, g')  -> (x, g')
  (Nothing, g') -> draw s g'
