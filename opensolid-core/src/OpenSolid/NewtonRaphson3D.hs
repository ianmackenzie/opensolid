{-# LANGUAGE UnboxedTuples #-}

module OpenSolid.NewtonRaphson3D
  ( Function
  , solveFrom
  , solveIn
  )
where

import OpenSolid.Interval (Interval)
import OpenSolid.Interval qualified as Interval
import OpenSolid.Prelude
import OpenSolid.Tolerance qualified as Tolerance
import OpenSolid.Unboxed.Math

type Function = Vector3D# -> (# Vector3D#, Matrix3D# #)

magnitude# :: Vector3D# -> Double#
magnitude# vector# = sqrt# (vector# `dot#` vector#)

solveFrom ::
  Number ->
  Number ->
  Number ->
  Function ->
  Fuzzy (Number, Number, Number)
solveFrom a0 b0 c0 function = do
  let Quantity# a0# = a0
  let Quantity# b0# = b0
  let Quantity# c0# = c0
  let inputs0# = Vector3D## a0# b0# c0#
  let (# outputs0#, jacobian0# #) = function inputs0#
  let magnitude0# = magnitude# outputs0#
  solve function inputs0# outputs0# magnitude0# jacobian0#

solveIn ::
  Interval Unitless ->
  Interval Unitless ->
  Interval Unitless ->
  Function ->
  Fuzzy (Number, Number, Number)
solveIn aRange bRange cRange function = do
  let a0 = Interval.midpoint aRange
  let b0 = Interval.midpoint bRange
  let c0 = Interval.midpoint cRange
  (aSolution, bSolution, cSolution) <- solveFrom a0 b0 c0 function
  let aValid = unitless (aSolution ^ aRange)
  let bValid = unitless (bSolution ^ bRange)
  let cValid = unitless (cSolution ^ cRange)
  if aValid && bValid && cValid
    then Resolved (aSolution, bSolution, cSolution)
    else Unresolved

solve ::
  Function ->
  Vector3D# ->
  Vector3D# ->
  Double# ->
  Matrix3D# ->
  Fuzzy (Number, Number, Number)
solve function inputs1# outputs1# magnitude1# jacobian1# = do
  let step# = inverse3D# jacobian1# *# outputs1#
  let inputs2# = inputs1# -# step#
  let (# outputs2#, jacobian2# #) = function inputs2#
  let magnitude2# = magnitude# outputs2#
  case magnitude2# <# 0.5## *# magnitude1# of
    True# -> solve function inputs2# outputs2# magnitude2# jacobian2#
    False# -> validate inputs1# step#

validate :: Vector3D# -> Vector3D# -> Fuzzy (Number, Number, Number)
validate (Vector3D## a# b# c#) step# = do
  let Number# tolerance# = Tolerance.unitless
  case magnitude# step# <# tolerance# of
    True# -> Resolved (Number# a#, Number# b#, Number# c#)
    False# -> Unresolved
