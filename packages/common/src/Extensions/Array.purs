module Common.Extensions.Array (Plucked, pluck) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe)

type Plucked a = { plucked :: a, rest :: Array a }

pluck
  :: forall a
   . (a -> Boolean)
  -> Array a
  -> Maybe (Plucked a)
pluck predicate xs = do
  let
    { init, rest } = Array.span (not <<< predicate) xs
  { head, tail } <- Array.uncons rest
  pure { plucked: head, rest: init <> tail }
