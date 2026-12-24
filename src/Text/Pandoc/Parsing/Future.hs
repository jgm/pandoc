{-# OPTIONS_GHC -fexpose-all-unfoldings #-}
{- |
   Module      : Text.Pandoc.Parsing.Future
   Copyright   : Copyright (C) 2006-2024 John MacFarlane
   License     : GPL-2.0-or-later
   Maintainer  : John MacFarlane <jgm@berkeley.edu>

Future type for parsing.
-}

module Text.Pandoc.Parsing.Future
  ( Future (..)
  , runF
  , askF
  , asksF
  , returnF
  )
where

-- | A value that may depend on the final parser state.  Values that
-- don't are computed right away; the others wait until all relevant
-- information has been parsed and made available in the parser state.
data Future s a = Now !a
                | Later (s -> a)

instance Functor (Future s) where
  fmap f (Now x)   = Now (f x)
  fmap f (Later g) = Later (f . g)

instance Applicative (Future s) where
  pure = Now
  Now f   <*> x       = fmap f x
  Later f <*> Now x   = Later (\s -> f s x)
  Later f <*> Later g = Later (\s -> f s (g s))

instance Monad (Future s) where
  Now x   >>= f = f x
  Later g >>= f = Later (\s -> runF (f (g s)) s)

instance Semigroup a => Semigroup (Future s a) where
  (<>) = liftA2 (<>)

instance Monoid a => Monoid (Future s a) where
  mempty = Now mempty

-- | Run a delayed action with the given state.
runF :: Future s a -> s -> a
runF (Now x)   _ = x
runF (Later f) s = f s

askF :: Future s s
askF = Later id

asksF :: (s -> a) -> Future s a
asksF = Later

returnF :: Monad m => a -> m (Future s a)
returnF = return . return
