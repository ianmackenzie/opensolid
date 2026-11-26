module OpenSolid.Octants
  ( Octants
  , with
  , toList
  , bottomBackLeft
  , bottomBackRight
  , bottomFrontLeft
  , bottomFrontRight
  , topBackLeft
  , topBackRight
  , topFrontLeft
  , topFrontRight
  )
where

import OpenSolid.List qualified as List
import OpenSolid.Prelude
import Prelude qualified

data Octants a = Octants
  { bottomBackLeft :: ~a
  , bottomBackRight :: ~a
  , bottomFrontLeft :: ~a
  , bottomFrontRight :: ~a
  , topBackLeft :: ~a
  , topBackRight :: ~a
  , topFrontLeft :: ~a
  , topFrontRight :: ~a
  }

instance Foldable Octants where
  foldr function init octants = List.foldr function init (toList octants)
  foldl function init octants = List.foldl function init (toList octants)

with ::
  ( "bottomBackLeft" ::: a
  , "bottomBackRight" ::: a
  , "bottomFrontLeft" ::: a
  , "bottomFrontRight" ::: a
  , "topBackLeft" ::: a
  , "topBackRight" ::: a
  , "topFrontLeft" ::: a
  , "topFrontRight" ::: a
  ) ->
  Octants a
with params =
  Octants
    { bottomBackLeft = params.bottomBackLeft
    , bottomBackRight = params.bottomBackRight
    , bottomFrontLeft = params.bottomFrontLeft
    , bottomFrontRight = params.bottomFrontRight
    , topBackLeft = params.topBackLeft
    , topBackRight = params.topBackRight
    , topFrontLeft = params.topFrontLeft
    , topFrontRight = params.topFrontRight
    }

toList :: Octants a -> List a
toList octants =
  [ octants.bottomBackLeft
  , octants.bottomBackRight
  , octants.bottomFrontLeft
  , octants.bottomFrontRight
  , octants.topBackLeft
  , octants.topBackRight
  , octants.topFrontLeft
  , octants.topFrontRight
  ]

bottomBackLeft :: Octants a -> a
bottomBackLeft octants = octants.bottomBackLeft

bottomBackRight :: Octants a -> a
bottomBackRight octants = octants.bottomBackRight

bottomFrontLeft :: Octants a -> a
bottomFrontLeft octants = octants.bottomFrontLeft

bottomFrontRight :: Octants a -> a
bottomFrontRight octants = octants.bottomFrontRight

topBackLeft :: Octants a -> a
topBackLeft octants = octants.topBackLeft

topBackRight :: Octants a -> a
topBackRight octants = octants.topBackRight

topFrontLeft :: Octants a -> a
topFrontLeft octants = octants.topFrontLeft

topFrontRight :: Octants a -> a
topFrontRight octants = octants.topFrontRight
