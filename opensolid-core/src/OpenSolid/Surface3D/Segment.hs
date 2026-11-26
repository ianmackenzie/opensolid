module OpenSolid.Surface3D.Segment
  ( Segment (..)
  , Location (..)
  , location
  , domain
  , range
  , partialDerivativeRanges
  , secondPartialDerivativeRanges
  , normalVectorRange
  , normalDirectionRange
  , isDegenerate
  , isMonotonic
  , quadrants
  , areDistinct
  , haveCrossingNormals
  )
where

import Data.Hashable (Hashable)
import GHC.Generics (Generic)
import OpenSolid.Bisection qualified as Bisection
import OpenSolid.Bounded (Bounded)
import OpenSolid.Bounded qualified as Bounded
import OpenSolid.Bounds3D (Bounds3D)
import OpenSolid.DirectionBounds3D (DirectionBounds3D)
import OpenSolid.DirectionBounds3D qualified as DirectionBounds3D
import OpenSolid.NonEmpty qualified as NonEmpty
import OpenSolid.Prelude
import OpenSolid.Quadrants (Quadrants)
import OpenSolid.Quadrants qualified as Quadrants
import OpenSolid.Units (SquareMeters)
import OpenSolid.UvBounds (UvBounds)
import OpenSolid.VectorBounds3D (VectorBounds3D)

data Location = Location
  { depth :: Int
  , uIndex :: Int
  , vIndex :: Int
  }
  deriving (Eq, Generic, Hashable)

data Segment space = Segment
  { location :: Location
  , domain :: UvBounds
  , range :: ~(Bounds3D space)
  , partialDerivativeRanges :: (VectorBounds3D Meters space, VectorBounds3D Meters space)
  , secondPartialDerivativeRanges ::
      ( VectorBounds3D Meters space
      , VectorBounds3D Meters space
      , VectorBounds3D Meters space
      )
  , normalVectorRange :: ~(VectorBounds3D SquareMeters space)
  , normalDirectionRange :: ~(DirectionBounds3D space)
  , isDegenerate :: ~Bool
  , isMonotonic :: ~Bool
  , quadrants :: Quadrants (Segment space)
  , leftNeighbor :: Maybe (Segment space)
  , rightNeighbor :: Maybe (Segment space)
  , bottomNeighbor :: Maybe (Segment space)
  , topNeighbor :: Maybe (Segment space)
  }

instance Bounded (Segment space) UvBounds where
  {-# INLINE bounds #-}
  bounds = domain

instance space1 ~ space2 => Bounded (Segment space1) (Bounds3D space2) where
  {-# INLINE bounds #-}
  bounds = range

instance Bisection.Segment (Segment space) UvBounds where
  children segment =
    NonEmpty.four
      segment.quadrants.bottomLeft
      segment.quadrants.bottomRight
      segment.quadrants.topLeft
      segment.quadrants.topRight

location :: Segment space -> Location
location segment = segment.location

domain :: Segment space -> UvBounds
domain segment = segment.domain

range :: Segment space -> Bounds3D space
range segment = segment.range

partialDerivativeRanges ::
  Segment space ->
  (VectorBounds3D Meters space, VectorBounds3D Meters space)
partialDerivativeRanges = (.partialDerivativeRanges)

secondPartialDerivativeRanges ::
  Segment space ->
  ( VectorBounds3D Meters space
  , VectorBounds3D Meters space
  , VectorBounds3D Meters space
  )
secondPartialDerivativeRanges = (.secondPartialDerivativeRanges)

normalVectorRange :: Segment space -> VectorBounds3D SquareMeters space
normalVectorRange = (.normalVectorRange)

normalDirectionRange :: Segment space -> DirectionBounds3D space
normalDirectionRange = (.normalDirectionRange)

isDegenerate :: Segment space -> Bool
isDegenerate = (.isDegenerate)

isMonotonic :: Segment space -> Bool
isMonotonic = (.isMonotonic)

quadrants :: Segment space -> Quadrants (Segment space)
quadrants = (.quadrants)

areDistinct :: Tolerance Meters => Segment space -> Segment space -> Bool
areDistinct segment1 segment2 = not (range segment1 ^ range segment2)

haveCrossingNormals :: Segment space -> Segment space -> Bool
haveCrossingNormals segment1 segment2 =
  DirectionBounds3D.areIndependent (normalDirectionRange segment1) (normalDirectionRange segment2)
