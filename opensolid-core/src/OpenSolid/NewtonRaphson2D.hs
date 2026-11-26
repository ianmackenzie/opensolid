{-# LANGUAGE UnboxedTuples #-}

module OpenSolid.NewtonRaphson2D
  ( Function
  , solveFrom
  , solveIn
  , function2D
  , function3D
  )
where

import OpenSolid.Interval (Interval)
import OpenSolid.Interval qualified as Interval
import OpenSolid.Prelude
import OpenSolid.Primitives (Vector2D (V2D#))
import OpenSolid.Tolerance qualified as Tolerance
import OpenSolid.Unboxed.Math
import OpenSolid.UvPoint (UvPoint, data UvPoint)
import OpenSolid.Vector3D (Vector3D)

type Function = Vector2D# -> (# Vector2D#, Matrix2D# #)

magnitude# :: Vector2D# -> Double#
magnitude# vector# = sqrt# (vector# `dot#` vector#)

solveFrom :: Number -> Number -> Function -> Fuzzy (Number, Number)
solveFrom a0 b0 function = do
  let Quantity# a0# = a0
  let Quantity# b0# = b0
  let inputs0# = Vector2D## a0# b0#
  let (# outputs0#, jacobian0# #) = function inputs0#
  let magnitude0# = magnitude# outputs0#
  solve function inputs0# outputs0# magnitude0# jacobian0#

solveIn :: Interval Unitless -> Interval Unitless -> Function -> Fuzzy (Number, Number)
solveIn aRange bRange function = do
  let a0 = Interval.midpoint aRange
  let b0 = Interval.midpoint bRange
  (aSolution, bSolution) <- solveFrom a0 b0 function
  let aValid = unitless (aSolution ^ aRange)
  let bValid = unitless (bSolution ^ bRange)
  if aValid && bValid then Resolved (aSolution, bSolution) else Unresolved

solve :: Function -> Vector2D# -> Vector2D# -> Double# -> Matrix2D# -> Fuzzy (Number, Number)
solve function inputs1# outputs1# magnitude1# jacobian1# = do
  let step# = inverse2D# jacobian1# *# outputs1#
  let inputs2# = inputs1# -# step#
  let (# outputs2#, jacobian2# #) = function inputs2#
  let magnitude2# = magnitude# outputs2#
  case magnitude2# <# 0.5## *# magnitude1# of
    True# -> solve function inputs2# outputs2# magnitude2# jacobian2#
    False# -> validate inputs1# step#

validate :: Vector2D# -> Vector2D# -> Fuzzy (Number, Number)
validate (Vector2D## a# b#) step# = do
  let Number# tolerance# = Tolerance.unitless
  case magnitude# step# <# tolerance# of
    True# -> Resolved (Number# a#, Number# b#)
    False# -> Unresolved

{-# INLINE function2D #-}
function2D :: (UvPoint -> (# Vector2D units, Vector2D units, Vector2D units #)) -> Function
function2D function (Vector2D## u# v#) = do
  let uvPoint = UvPoint (Quantity# u#) (Quantity# v#)
  let (# V2D# f#, V2D# du#, V2D# dv# #) = function uvPoint
  (# f#, columns2D# du# dv# #)

function3D ::
  (UvPoint -> (# Vector3D units space, Vector3D units space, Vector3D units space #)) ->
  Function
function3D function (Vector2D## u# v#) = do
  let uvPoint = UvPoint (Quantity# u#) (Quantity# v#)
  let (# f, du, dv #) = function uvPoint
  let Quantity# x# = f `dot_` du
  let Quantity# y# = f `dot_` dv
  let Quantity# uu# = du `dot_` du
  let Quantity# uv# = du `dot_` dv
  let Quantity# vv# = dv `dot_` dv
  let jacobian# =
        Matrix2D##
          (# uu#, uv# #)
          (# uv#, vv# #)
  (# Vector2D## x# y#, jacobian# #)
