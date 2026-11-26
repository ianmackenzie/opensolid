module OpenSolid.ArcLength (parameterization) where

import OpenSolid.Bezier qualified as Bezier
import OpenSolid.Interval qualified as Interval
import OpenSolid.Lobatto qualified as Lobatto
import OpenSolid.Number qualified as Number
import OpenSolid.Prelude
import OpenSolid.Quantity qualified as Quantity
import OpenSolid.Tolerance qualified as Tolerance
import OpenSolid.Unboxed.Math
import OpenSolid.Uniform (Uniform)
import OpenSolid.Uniform qualified as Uniform

data Tree units
  = Node (Quantity units) (Tree units) (Tree units)
  | Leaf (Quantity units) Double# Double# Double# Double# Double# Double#
  | DegenerateStart (Quantity units) Double# Double# Double# Double#
  | DegenerateEnd (Quantity units) Double# Double# Double# Double#

parameterization ::
  (Number -> Quantity units) ->
  (Number -> Quantity units) ->
  (Quantity units, Uniform -> Number)
parameterization dsdt d2sdt2 = do
  let dsdt1 = dsdt 0.0
  let dsdt2 = dsdt Lobatto.p2
  let dsdt3 = dsdt Lobatto.p3
  let dsdt4 = dsdt 1.0
  let dsdtMin = dsdt1 `min` dsdt2 `min` dsdt3 `min` dsdt4
  let dsdtMax = dsdt1 `max` dsdt2 `max` dsdt3 `max` dsdt4
  let dsdtTolerance = Tolerance.unitless * dsdtMax -- Reasonable tolerance for comparing ds/dt values
  let (isConstant, hasDegenerateStart, hasDegenerateEnd) =
        Tolerance.using dsdtTolerance do
          (dsdtMin ~= dsdtMax, dsdt1 ~= Quantity.zero, dsdt4 ~= Quantity.zero)
  if isConstant
    then (dsdt1, Uniform.unwrap) -- Constant-speed curve (e.g. line or arc)
    else do
      let initialEstimate = Lobatto.estimate dsdt1 dsdt2 dsdt3 dsdt4
      let (length, tree) =
            buildTree 1 dsdt d2sdt2 hasDegenerateStart hasDegenerateEnd 0.0 1.0 dsdt1 dsdt4 initialEstimate
      let uniformParameterization rValue = evaluate tree (length * rValue)
      (length, uniformParameterization)

evaluate :: Tree units -> Quantity units -> Number
evaluate tree s = case tree of
  Node leftLength leftTree rightTree
    | s < leftLength -> evaluate leftTree s
    | otherwise -> evaluate rightTree (s - leftLength)
  Leaf segmentLength t1# t2# t3# t4# t5# t6# -> do
    let Number# r# = Number.clampTo Interval.unit (s / segmentLength)
    Number# (quinticBezier# t1# t2# t3# t4# t5# t6# r#)
  DegenerateStart segmentLength q1# q2# q3# q4# -> do
    let Number# r# = Number.clampTo Interval.unit (s / segmentLength)
    Number# (sqrt# (cubicBezier# q1# q2# q3# q4# r#))
  DegenerateEnd segmentLength q1# q2# q3# q4# -> do
    let Number# r# = 1.0 - Number.clampTo Interval.unit (s / segmentLength)
    Number# (1.0## -# sqrt# (cubicBezier# q1# q2# q3# q4# r#))

buildTree ::
  Int ->
  (Number -> Quantity units) ->
  (Number -> Quantity units) ->
  Bool ->
  Bool ->
  Number ->
  Number ->
  Quantity units ->
  Quantity units ->
  Quantity units ->
  (Quantity units, Tree units)
buildTree
  depth
  dsdt
  d2sdt2
  hasDegenerateStart
  hasDegenerateEnd
  tStart
  tEnd
  dsdtStart
  dsdtEnd
  coarseEstimate = do
    let tMid = Number.midpoint tStart tEnd
    let dsdtMid = dsdt tMid
    let dsdtLeft2 = dsdt (Number.interpolateFrom tStart tMid Lobatto.p2)
    let dsdtLeft3 = dsdt (Number.interpolateFrom tStart tMid Lobatto.p3)
    let dsdtRight2 = dsdt (Number.interpolateFrom tMid tEnd Lobatto.p2)
    let dsdtRight3 = dsdt (Number.interpolateFrom tMid tEnd Lobatto.p3)
    let halfWidth = 0.5 * (tEnd - tStart)
    let leftEstimate = halfWidth * Lobatto.estimate dsdtStart dsdtLeft2 dsdtLeft3 dsdtMid
    let rightEstimate = halfWidth * Lobatto.estimate dsdtMid dsdtRight2 dsdtRight3 dsdtEnd
    let fineEstimate = leftEstimate + rightEstimate
    let converged = Quantity.abs (fineEstimate - coarseEstimate) <= 1e-12 * fineEstimate
    let includesDegenerateStart = hasDegenerateStart && tStart == 0.0
    let includesDegenerateEnd = hasDegenerateEnd && tEnd == 1.0
    if (depth >= 10 || converged) && not (includesDegenerateStart && includesDegenerateEnd)
      then do
        let d2sdt2Start = d2sdt2 tStart
        let d2sdt2End = d2sdt2 tEnd
        let segmentLength = fineEstimate
        if
          | includesDegenerateStart -> do
              let qEnd = Quantity.squared tEnd
              let dqdrStart = 2.0 * segmentLength / d2sdt2Start
              let dqdrEnd = 2.0 * tEnd * segmentLength / dsdtEnd
              let (Quantity# q1#, Quantity# q2#, Quantity# q3#, Quantity# q4#) =
                    Bezier.cubicHermite 0.0 dqdrStart qEnd dqdrEnd
              (segmentLength, DegenerateStart segmentLength q1# q2# q3# q4#)
          | includesDegenerateEnd -> do
              let qStart = Quantity.squared (1.0 - tStart)
              let dqdrStart = 2.0 * (1.0 - tStart) * segmentLength / dsdtStart
              let dqdrEnd = -2.0 * segmentLength / d2sdt2End
              let (Quantity# q1#, Quantity# q2#, Quantity# q3#, Quantity# q4#) =
                    Bezier.cubicHermite 0.0 dqdrEnd qStart dqdrStart
              (segmentLength, DegenerateEnd segmentLength q1# q2# q3# q4#)
          | otherwise -> do
              let dtdrStart = segmentLength / dsdtStart
              let dtdrEnd = segmentLength / dsdtEnd
              let d2tdr2Start =
                    -segmentLength ?*? d2sdt2Start * dtdrStart / Quantity.squared_ dsdtStart
              let d2tdr2End =
                    -segmentLength ?*? d2sdt2End * dtdrEnd / Quantity.squared_ dsdtEnd
              let (t1, t2, t3, t4, t5, t6) =
                    Bezier.quinticHermite tStart dtdrStart d2tdr2Start tEnd dtdrEnd d2tdr2End
              let Quantity# t1# = t1
              let Quantity# t2# = t2
              let Quantity# t3# = t3
              let Quantity# t4# = t4
              let Quantity# t5# = t5
              let Quantity# t6# = t6
              (segmentLength, Leaf segmentLength t1# t2# t3# t4# t5# t6#)
      else do
        let (leftLength, leftTree) =
              buildTree
                (depth + 1)
                dsdt
                d2sdt2
                hasDegenerateStart
                hasDegenerateEnd
                tStart
                tMid
                dsdtStart
                dsdtMid
                leftEstimate
        let (rightLength, rightTree) =
              buildTree
                (depth + 1)
                dsdt
                d2sdt2
                hasDegenerateStart
                hasDegenerateEnd
                tMid
                tEnd
                dsdtMid
                dsdtEnd
                rightEstimate
        (leftLength + rightLength, Node leftLength leftTree rightTree)
