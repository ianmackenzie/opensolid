module OpenSolid.Fuzzy
  ( Fuzzy (Resolved, Unresolved)
  , sequence
  , collect
  , oneOf
  , map
  , fromMaybe
  , isResolved
  )
where

import OpenSolid.Prelude
import Prelude qualified

fromMaybe :: Maybe a -> Fuzzy a
fromMaybe (Just value) = Resolved value
fromMaybe Nothing = Unresolved

isResolved :: Fuzzy a -> Bool
isResolved (Resolved _) = True
isResolved Unresolved = False

map :: (a -> b) -> Fuzzy a -> Fuzzy b
map = Prelude.fmap

sequence :: Traversable list => list (Fuzzy a) -> Fuzzy (list a)
sequence = Prelude.sequence

collect :: Traversable list => (a -> Fuzzy b) -> list a -> Fuzzy (list b)
collect = Prelude.mapM

oneOf :: List (Fuzzy a) -> Fuzzy a
oneOf fuzzies = case fuzzies of
  Resolved value : _ -> Resolved value
  Unresolved : rest -> oneOf rest
  [] -> Unresolved
