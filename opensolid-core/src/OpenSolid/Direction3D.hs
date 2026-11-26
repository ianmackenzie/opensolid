module OpenSolid.Direction3D
  ( Direction3D
  , components
  , unsafe
  , unwrap
  , coerce
  , upward
  , downward
  , forward
  , backward
  , rightward
  , leftward
  , polar
  , perpendicularDirection
  , forwardComponent
  , backwardComponent
  , rightwardComponent
  , leftwardComponent
  , upwardComponent
  , downwardComponent
  , zUpComponents
  , yUpComponents
  , angleFrom
  , areParallel
  , areIndependent
  , arePerpendicular
  , placeIn
  , relativeTo
  , transformBy
  , rotateIn
  , mirrorIn
  , rotateAround
  , mirrorAcross
  , random
  , compromise
  )
where

import Data.Coerce qualified
import OpenSolid.Angle (Angle)
import OpenSolid.Angle qualified as Angle
import OpenSolid.Convention3D (Convention3D)
import OpenSolid.Number qualified as Number
import {-# SOURCE #-} OpenSolid.Orientation3D qualified as Orientation3D
import OpenSolid.Prelude
import OpenSolid.Primitives
  ( Axis3D
  , Direction3D (Direction3D, Unit3D)
  , Frame3D
  , Orientation3D
  , Plane3D (Plane3D)
  , PlaneOrientation3D (PlaneOrientation3D)
  , Vector3D (Vector3D)
  )
import OpenSolid.Random qualified as Random
import OpenSolid.Transform.Tag qualified as Transform.Tag
import OpenSolid.Vector3D qualified as Vector3D
import OpenSolid.VectorTransform3D (VectorTransform3D)

-- | Get the XYZ components of a direction, given an XYZ coordinate convention to use.
{-# INLINE components #-}
components :: Convention3D -> Direction3D space -> (Number, Number, Number)
components convention (Unit3D vector) = Vector3D.components convention vector

unsafe :: Vector3D Unitless space -> Direction3D space
unsafe = Unit3D

{-# INLINE unwrap #-}
unwrap :: Direction3D space -> Vector3D Unitless space
unwrap (Unit3D vector) = vector

{-# INLINE coerce #-}
coerce :: Direction3D space1 -> Direction3D space2
coerce = Data.Coerce.coerce

{-# INLINE lift #-}
lift ::
  (Vector3D Unitless spaceA -> Vector3D Unitless spaceB) ->
  Direction3D spaceA ->
  Direction3D spaceB
lift function (Unit3D vector) = Unit3D (function vector)

upward :: Orientation3D space -> Direction3D space
upward = Orientation3D.upwardDirection

downward :: Orientation3D space -> Direction3D space
downward = Orientation3D.downwardDirection

forward :: Orientation3D space -> Direction3D space
forward = Orientation3D.forwardDirection

backward :: Orientation3D space -> Direction3D space
backward = Orientation3D.backwardDirection

rightward :: Orientation3D space -> Direction3D space
rightward = Orientation3D.rightwardDirection

leftward :: Orientation3D space -> Direction3D space
leftward = Orientation3D.leftwardDirection

polar :: Plane3D space -> Angle -> Direction3D space
polar (Plane3D _ (PlaneOrientation3D i j _)) angle =
  Unit3D (Angle.cos angle * i + Angle.sin angle * j)

-- | Generate an arbitrary direction perpendicular to the given one.
perpendicularDirection :: Direction3D space -> Direction3D space
perpendicularDirection (Direction3D dx dy dz) = do
  let absX = Number.abs dx
  let absY = Number.abs dy
  let absZ = Number.abs dz
  if
    | absX <= absY && absX <= absZ -> do
        let scale = Number.hypot2 dy dz
        Direction3D 0.0 (-dz / scale) (dy / scale)
    | absY <= absX && absY <= absZ -> do
        let scale = Number.hypot2 dx dz
        Direction3D (dz / scale) 0.0 (-dx / scale)
    | otherwise -> do
        let scale = Number.hypot2 dx dy
        Direction3D (-dy / scale) (dx / scale) 0.0

forwardComponent :: Direction3D space -> Number
forwardComponent (Unit3D vector) = Vector3D.forwardComponent vector

backwardComponent :: Direction3D space -> Number
backwardComponent (Unit3D vector) = Vector3D.backwardComponent vector

leftwardComponent :: Direction3D space -> Number
leftwardComponent (Unit3D vector) = Vector3D.leftwardComponent vector

rightwardComponent :: Direction3D space -> Number
rightwardComponent (Unit3D vector) = Vector3D.rightwardComponent vector

upwardComponent :: Direction3D space -> Number
upwardComponent (Unit3D vector) = Vector3D.upwardComponent vector

downwardComponent :: Direction3D space -> Number
downwardComponent (Unit3D vector) = Vector3D.downwardComponent vector

{-| Get the XYZ components of a direction using a Z-up coordinate convention.

This is a convention where positive X is rightward, positive Y is forward and positive Z is upward.
-}
zUpComponents :: Direction3D space -> (Number, Number, Number)
zUpComponents (Unit3D vector) = Vector3D.zUpComponents vector

{-| Get the XYZ components of a direction using a Y-up coordinate convention.

This is a convention where positive X is leftward, positive Y is upward, and positive Z is forward.
-}
yUpComponents :: Direction3D space -> (Number, Number, Number)
yUpComponents (Unit3D vector) = Vector3D.yUpComponents vector

{-| Measure the angle from one direction to another.

The result will always be between 0 and 180 degrees.
-}
angleFrom :: Direction3D space -> Direction3D space -> Angle
angleFrom d1 d2 = Angle.atan2 (Vector3D.magnitude (d1 `cross` d2)) (d1 `dot` d2)

areParallel :: Direction3D space -> Direction3D space -> Bool
areParallel d1 d2 = unitless (d1 ~= d2 || d1 ~= -d2)

areIndependent :: Direction3D space -> Direction3D space -> Bool
areIndependent d1 d2 = not (areParallel d1 d2)

arePerpendicular :: Direction3D space -> Direction3D space -> Bool
arePerpendicular d1 d2 = unitless (d1 `dot` d2 ~= 0.0)

-- | Convert a direction defined in local coordinates to one defined in global coordinates.
placeIn :: Frame3D global local -> Direction3D local -> Direction3D global
placeIn frame = lift (Vector3D.placeIn frame)

-- | Convert a direction defined in global coordinates to one defined in local coordinates.
relativeTo :: Frame3D global local -> Direction3D global -> Direction3D local
relativeTo frame = lift (Vector3D.relativeTo frame)

transformBy ::
  Transform.Tag.IsOrthonormal tag =>
  VectorTransform3D tag space ->
  Direction3D space ->
  Direction3D space
transformBy transform = lift (Vector3D.transformBy transform)

{-| Rotate a direction in a given other direction.

This is equivalent to rotating around an axis with the given direction.
-}
rotateIn :: Direction3D space -> Angle -> Direction3D space -> Direction3D space
rotateIn axisDirection angle = lift (Vector3D.rotateIn axisDirection angle)

{-| Mirror a direction in a given other direction.

This is equivalent to mirroring across a plane with the given normal direction.
-}
mirrorIn :: Direction3D space -> Direction3D space -> Direction3D space
mirrorIn mirrorDirection = lift (Vector3D.mirrorIn mirrorDirection)

-- | Rotate around the given axis by the given angle.
rotateAround :: Axis3D space -> Angle -> Direction3D space -> Direction3D space
rotateAround axis angle = lift (Vector3D.rotateAround axis angle)

-- | Mirror across the given plane.
mirrorAcross :: Plane3D space -> Direction3D space -> Direction3D space
mirrorAcross plane = lift (Vector3D.mirrorAcross plane)

-- | Generate a random direction.
random :: Random.Generator (Direction3D space)
random = do
  theta <- Random.quantity -Angle.pi Angle.pi
  phi <- Random.map Angle.asin (Random.number -1.0 1.0)
  let cosPhi = Angle.cos phi
  let vector = Vector3D (cosPhi * Angle.cos theta) (cosPhi * Angle.sin theta) (Angle.sin phi)
  Random.return (Unit3D vector)

{-| Choose a direction that is maximally parallel to the two given directions.

This is effectively the 'mean' of the two directions
(the re-normalized sum of the two unit vectors)
after flipping the second direction (if necessary)
to have a non-negative dot product with the first.
-}
compromise :: Direction3D space -> Direction3D space -> Direction3D space
compromise (Unit3D first) (Unit3D second) = do
  let sum = if first `dot` second >= 0.0 then first + second else first - second
  Unit3D (sum / Vector3D.magnitude sum)
