module OpenSolid.DirectionBounds3D
  ( DirectionBounds3D
  , unsafe
  , unwrap
  , constant
  , aggregate2
  , aggregate3
  , aggregate
  , aggregateOf
  , xComponent
  , yComponent
  , zComponent
  , isResolved
  , areDistinct
  , areIndependent
  )
where

import Data.Coerce qualified
import OpenSolid.Direction3D (Direction3D)
import OpenSolid.Interval (Interval)
import OpenSolid.Prelude
import OpenSolid.Vector3D (Vector3D)
import OpenSolid.Vector3D qualified as Vector3D
import OpenSolid.VectorBounds3D (VectorBounds3D)
import OpenSolid.VectorBounds3D qualified as VectorBounds3D

newtype DirectionBounds3D space
  = UnitBounds3D (VectorBounds3D Unitless space)
  deriving (Show)

instance Negation (DirectionBounds3D space) where
  negate (UnitBounds3D vectorBounds) = UnitBounds3D (negate vectorBounds)

instance Multiplication Sign (DirectionBounds3D space) (DirectionBounds3D space) where
  Positive * directionBounds = directionBounds
  Negative * directionBounds = -directionBounds

instance Multiplication_ Sign (DirectionBounds3D space) (DirectionBounds3D space) where
  Positive ?*? directionBounds = directionBounds
  Negative ?*? directionBounds = -directionBounds

instance Multiplication (DirectionBounds3D space) Sign (DirectionBounds3D space) where
  directionBounds * Positive = directionBounds
  directionBounds * Negative = -directionBounds

instance Multiplication_ (DirectionBounds3D space) Sign (DirectionBounds3D space) where
  directionBounds ?*? Positive = directionBounds
  directionBounds ?*? Negative = -directionBounds

instance
  Multiplication
    (Quantity units)
    (DirectionBounds3D space)
    (VectorBounds3D units space)
  where
  value * UnitBounds3D vectorBounds = value * vectorBounds

instance
  Multiplication
    (DirectionBounds3D space)
    (Quantity units)
    (VectorBounds3D units space)
  where
  UnitBounds3D vectorBounds * value = vectorBounds * value

instance
  Multiplication
    (Interval units)
    (DirectionBounds3D space)
    (VectorBounds3D units space)
  where
  interval * UnitBounds3D vectorBounds = interval * vectorBounds

instance
  Multiplication
    (DirectionBounds3D space)
    (Interval units)
    (VectorBounds3D units space)
  where
  UnitBounds3D vectorBounds * interval = vectorBounds * interval

instance
  space1 ~ space2 =>
  DotMultiplication (DirectionBounds3D space1) (DirectionBounds3D space2) (Interval Unitless)
  where
  UnitBounds3D vectorBounds1 `dot` UnitBounds3D vectorBounds2 =
    vectorBounds1 `dot` vectorBounds2

instance
  space1 ~ space2 =>
  DotMultiplication (DirectionBounds3D space1) (VectorBounds3D units space2) (Interval units)
  where
  UnitBounds3D vectorBounds1 `dot` vectorBounds2 = vectorBounds1 `dot` vectorBounds2

instance
  space1 ~ space2 =>
  DotMultiplication (VectorBounds3D units space1) (DirectionBounds3D space2) (Interval units)
  where
  vectorBounds1 `dot` UnitBounds3D vectorBounds2 = vectorBounds1 `dot` vectorBounds2

instance
  space1 ~ space2 =>
  DotMultiplication (DirectionBounds3D space1) (Direction3D space2) (Interval Unitless)
  where
  UnitBounds3D vectorBounds `dot` direction = vectorBounds `dot` direction

instance
  space1 ~ space2 =>
  DotMultiplication (Direction3D space1) (DirectionBounds3D space2) (Interval Unitless)
  where
  direction `dot` UnitBounds3D vectorBounds = direction `dot` vectorBounds

instance
  space1 ~ space2 =>
  DotMultiplication (DirectionBounds3D space1) (Vector3D units space2) (Interval units)
  where
  UnitBounds3D vectorBounds `dot` vector = vectorBounds `dot` vector

instance
  space1 ~ space2 =>
  DotMultiplication (Vector3D units space1) (DirectionBounds3D space2) (Interval units)
  where
  vector `dot` UnitBounds3D vectorBounds = vector `dot` vectorBounds

instance
  space1 ~ space2 =>
  CrossMultiplication
    (DirectionBounds3D space1)
    (DirectionBounds3D space2)
    (VectorBounds3D Unitless space1)
  where
  UnitBounds3D vectorBounds1 `cross` UnitBounds3D vectorBounds2 =
    vectorBounds1 `cross` vectorBounds2

instance
  space1 ~ space2 =>
  CrossMultiplication
    (DirectionBounds3D space1)
    (VectorBounds3D units space2)
    (VectorBounds3D units space1)
  where
  UnitBounds3D vectorBounds1 `cross` vectorBounds2 = vectorBounds1 `cross` vectorBounds2

instance
  space1 ~ space2 =>
  CrossMultiplication
    (VectorBounds3D units space1)
    (DirectionBounds3D space2)
    (VectorBounds3D units space1)
  where
  vectorBounds1 `cross` UnitBounds3D vectorBounds2 = vectorBounds1 `cross` vectorBounds2

instance
  space1 ~ space2 =>
  CrossMultiplication
    (DirectionBounds3D space1)
    (Direction3D space2)
    (VectorBounds3D Unitless space1)
  where
  UnitBounds3D vectorBounds `cross` direction = vectorBounds `cross` direction

instance
  space1 ~ space2 =>
  CrossMultiplication
    (Direction3D space1)
    (DirectionBounds3D space2)
    (VectorBounds3D Unitless space1)
  where
  direction `cross` UnitBounds3D vectorBounds = direction `cross` vectorBounds

instance
  space1 ~ space2 =>
  CrossMultiplication
    (DirectionBounds3D space1)
    (Vector3D units space2)
    (VectorBounds3D units space1)
  where
  UnitBounds3D vectorBounds `cross` vector = vectorBounds `cross` vector

instance
  space1 ~ space2 =>
  CrossMultiplication
    (Vector3D units space1)
    (DirectionBounds3D space2)
    (VectorBounds3D units space1)
  where
  vector `cross` UnitBounds3D vectorBounds = vector `cross` vectorBounds

unsafe :: VectorBounds3D Unitless space -> DirectionBounds3D space
unsafe = UnitBounds3D

unwrap :: DirectionBounds3D space -> VectorBounds3D Unitless space
unwrap (UnitBounds3D vectorBounds) = vectorBounds

constant :: Direction3D space -> DirectionBounds3D space
constant direction = UnitBounds3D (VectorBounds3D.constant (Vector3D.unit direction))

aggregate2 ::
  DirectionBounds3D space ->
  DirectionBounds3D space ->
  DirectionBounds3D space
aggregate2 (UnitBounds3D vectorBounds1) (UnitBounds3D vectorBounds2) =
  UnitBounds3D (VectorBounds3D.aggregate2 vectorBounds1 vectorBounds2)

aggregate3 ::
  DirectionBounds3D space ->
  DirectionBounds3D space ->
  DirectionBounds3D space ->
  DirectionBounds3D space
aggregate3 (UnitBounds3D vectorBounds1) (UnitBounds3D vectorBounds2) (UnitBounds3D vectorBounds3) =
  UnitBounds3D (VectorBounds3D.aggregate3 vectorBounds1 vectorBounds2 vectorBounds3)

-- | Construct a vector bounding box containing all vector bounding boxes in the given list.
aggregate :: NonEmpty (DirectionBounds3D space) -> DirectionBounds3D space
aggregate = aggregateOf id

aggregateOf :: (a -> DirectionBounds3D space) -> NonEmpty a -> DirectionBounds3D space
aggregateOf function list =
  UnitBounds3D (VectorBounds3D.aggregateOf (Data.Coerce.coerce . function) list)

xComponent :: DirectionBounds3D space -> Interval Unitless
xComponent (UnitBounds3D vectorBounds) = VectorBounds3D.xComponent vectorBounds

yComponent :: DirectionBounds3D space -> Interval Unitless
yComponent (UnitBounds3D vectorBounds) = VectorBounds3D.yComponent vectorBounds

zComponent :: DirectionBounds3D space -> Interval Unitless
zComponent (UnitBounds3D vectorBounds) = VectorBounds3D.zComponent vectorBounds

isResolved :: DirectionBounds3D space -> Bool
isResolved (UnitBounds3D vectorBounds) = VectorBounds3D.isResolved vectorBounds

areDistinct :: DirectionBounds3D space -> DirectionBounds3D space -> Bool
areDistinct (UnitBounds3D vectorBounds1) (UnitBounds3D vectorBounds2) =
  VectorBounds3D.areDistinct vectorBounds1 vectorBounds2

areIndependent :: DirectionBounds3D space -> DirectionBounds3D space -> Bool
areIndependent directionBounds1 directionBounds2 =
  areDistinct directionBounds1 directionBounds2
    && areDistinct directionBounds1 -directionBounds2
