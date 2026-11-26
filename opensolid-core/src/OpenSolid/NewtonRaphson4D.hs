{-# LANGUAGE UnboxedTuples #-}

module OpenSolid.NewtonRaphson4D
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

type Function = Vector4D# -> (# Vector4D#, Matrix4D# #)

magnitude# :: Vector4D# -> Double#
magnitude# vector# = sqrt# (vector# `dot#` vector#)

solveFrom ::
  Number ->
  Number ->
  Number ->
  Number ->
  Function ->
  Fuzzy (Number, Number, Number, Number)
solveFrom a0 b0 c0 d0 function = do
  let Quantity# a0# = a0
  let Quantity# b0# = b0
  let Quantity# c0# = c0
  let Quantity# d0# = d0
  let inputs0# = Vector4D## a0# b0# c0# d0#
  let (# outputs0#, jacobian0# #) = function inputs0#
  let magnitude0# = magnitude# outputs0#
  solve function inputs0# outputs0# magnitude0# jacobian0#

solveIn ::
  Interval Unitless ->
  Interval Unitless ->
  Interval Unitless ->
  Interval Unitless ->
  Function ->
  Fuzzy (Number, Number, Number, Number)
solveIn aRange bRange cRange dRange function = do
  let a0 = Interval.midpoint aRange
  let b0 = Interval.midpoint bRange
  let c0 = Interval.midpoint cRange
  let d0 = Interval.midpoint dRange
  (aSolution, bSolution, cSolution, dSolution) <- solveFrom a0 b0 c0 d0 function
  let aValid = unitless (aSolution ^ aRange)
  let bValid = unitless (bSolution ^ bRange)
  let cValid = unitless (cSolution ^ cRange)
  let dValid = unitless (dSolution ^ dRange)
  if aValid && bValid && cValid && dValid
    then Resolved (aSolution, bSolution, cSolution, dSolution)
    else Unresolved

solve ::
  Function ->
  Vector4D# ->
  Vector4D# ->
  Double# ->
  Matrix4D# ->
  Fuzzy (Number, Number, Number, Number)
solve function inputs1# outputs1# magnitude1# jacobian1# = do
  let step# = inverse4D# jacobian1# *# outputs1#
  let inputs2# = inputs1# -# step#
  let (# outputs2#, jacobian2# #) = function inputs2#
  let magnitude2# = magnitude# outputs2#
  case magnitude2# <# 0.5## *# magnitude1# of
    True# -> solve function inputs2# outputs2# magnitude2# jacobian2#
    False# -> validate inputs1# step#

validate :: Vector4D# -> Vector4D# -> Fuzzy (Number, Number, Number, Number)
validate (Vector4D## a# b# c# d#) step# = do
  let Number# tolerance# = Tolerance.unitless
  case magnitude# step# <# tolerance# of
    True# -> Resolved (Number# a#, Number# b#, Number# c#, Number# d#)
    False# -> Unresolved
