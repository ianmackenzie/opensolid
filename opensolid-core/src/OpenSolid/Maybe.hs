module OpenSolid.Maybe
  ( Maybe (Just, Nothing)
  , map
  , map2
  , oneOf
  , collect
  , sequence
  , isJust
  , isNothing
  , withDefault
  )
where

import OpenSolid.Prelude
import Prelude qualified

{-# INLINE map #-}
map :: (a -> b) -> Maybe a -> Maybe b
map = Prelude.fmap

{-# INLINE map2 #-}
map2 :: (a -> b -> c) -> Maybe a -> Maybe b -> Maybe c
map2 function (Just first) (Just second) = Just (function first second)
map2 _ Nothing _ = Nothing
map2 _ _ Nothing = Nothing

oneOf :: List (Maybe a) -> Maybe a
oneOf maybes = case maybes of
  Just value : _ -> Just value
  Nothing : rest -> oneOf rest
  [] -> Nothing

collect :: Traversable list => (a -> Maybe b) -> list a -> Maybe (list b)
collect = Prelude.mapM

sequence :: Traversable list => list (Maybe a) -> Maybe (list a)
sequence = Prelude.sequence

{-# INLINE isJust #-}
isJust :: Maybe a -> Bool
isJust (Just _) = True
isJust Nothing = False

{-# INLINE isNothing #-}
isNothing :: Maybe a -> Bool
isNothing Nothing = True
isNothing (Just _) = False

{-# INLINE withDefault #-}
withDefault :: a -> Maybe a -> a
withDefault _ (Just value) = value
withDefault fallback Nothing = fallback
