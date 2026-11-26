module OpenSolid.Quadrants
  ( Quadrants (..)
  , with
  , toList
  , bottomLeft
  , bottomRight
  , topLeft
  , topRight
  , map
  )
where

import OpenSolid.List qualified as List
import OpenSolid.Prelude
import Prelude qualified

data Quadrants a = Quadrants
  { bottomLeft :: ~a
  , bottomRight :: ~a
  , topLeft :: ~a
  , topRight :: ~a
  }

instance Foldable Quadrants where
  foldr function init quadrants = List.foldr function init (toList quadrants)
  foldl function init quadrants = List.foldl function init (toList quadrants)

with ::
  ( "bottomLeft" ::: a
  , "bottomRight" ::: a
  , "topLeft" ::: a
  , "topRight" ::: a
  ) ->
  Quadrants a
with params =
  Quadrants
    { bottomLeft = params.bottomLeft
    , bottomRight = params.bottomRight
    , topLeft = params.topLeft
    , topRight = params.topRight
    }

toList :: Quadrants a -> List a
toList quadrants =
  [ quadrants.bottomLeft
  , quadrants.bottomRight
  , quadrants.topLeft
  , quadrants.topRight
  ]

bottomLeft :: Quadrants a -> a
bottomLeft quadrants = quadrants.bottomLeft

bottomRight :: Quadrants a -> a
bottomRight quadrants = quadrants.bottomRight

topLeft :: Quadrants a -> a
topLeft quadrants = quadrants.topLeft

topRight :: Quadrants a -> a
topRight quadrants = quadrants.topRight

map :: (a -> b) -> Quadrants a -> Quadrants b
map function quadrants =
  Quadrants
    { bottomLeft = function quadrants.bottomLeft
    , bottomRight = function quadrants.bottomRight
    , topLeft = function quadrants.topLeft
    , topRight = function quadrants.topRight
    }
