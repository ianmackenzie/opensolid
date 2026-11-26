module OpenSolid.UvBounds
  ( UvBounds
  , data UvBounds
  , unitSquare
  , leftEdge
  , rightEdge
  , bottomEdge
  , topEdge
  , constant
  , uCoordinate
  , vCoordinate
  , centerPoint
  , aggregate2
  , aggregate
  , aggregateOf
  , overlap
  , isContainedIn
  , inclusion
  )
where

import OpenSolid.Bounds2D (Bounds2D (Bounds2D))
import OpenSolid.Bounds2D qualified as Bounds2D
import OpenSolid.Interval (Interval)
import OpenSolid.Interval qualified as Interval
import OpenSolid.Prelude
import OpenSolid.UvPoint (UvPoint)

type UvBounds = Bounds2D Unitless

{-# COMPLETE UvBounds #-}

-- | Construct a UV bounding box from its U and V coordinate intervals.
{-# INLINE UvBounds #-}
pattern UvBounds :: Interval Unitless -> Interval Unitless -> UvBounds
pattern UvBounds u v = Bounds2D u v

unitSquare :: UvBounds
unitSquare = Bounds2D Interval.unit Interval.unit

leftEdge :: UvBounds
leftEdge = UvBounds (Interval.constant 0.0) Interval.unit

rightEdge :: UvBounds
rightEdge = UvBounds (Interval.constant 1.0) Interval.unit

bottomEdge :: UvBounds
bottomEdge = UvBounds Interval.unit (Interval.constant 0.0)

topEdge :: UvBounds
topEdge = UvBounds Interval.unit (Interval.constant 1.0)

constant :: UvPoint -> UvBounds
constant = Bounds2D.constant

{-# INLINE uCoordinate #-}
uCoordinate :: UvBounds -> Interval Unitless
uCoordinate = Bounds2D.xCoordinate

{-# INLINE vCoordinate #-}
vCoordinate :: UvBounds -> Interval Unitless
vCoordinate = Bounds2D.yCoordinate

centerPoint :: UvBounds -> UvPoint
centerPoint = Bounds2D.centerPoint

aggregate2 :: UvBounds -> UvBounds -> UvBounds
aggregate2 = Bounds2D.aggregate2

aggregate :: NonEmpty UvBounds -> UvBounds
aggregate = Bounds2D.aggregate

aggregateOf :: (a -> UvBounds) -> NonEmpty a -> UvBounds
aggregateOf = Bounds2D.aggregateOf

overlap :: UvBounds -> UvBounds -> Number
overlap = Bounds2D.overlap

isContainedIn :: UvBounds -> UvBounds -> Bool
isContainedIn = Bounds2D.isContainedIn

inclusion :: UvPoint -> UvBounds -> Number
inclusion = Bounds2D.inclusion
