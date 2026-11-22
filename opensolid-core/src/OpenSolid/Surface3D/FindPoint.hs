{-# LANGUAGE UnboxedTuples #-}

module OpenSolid.Surface3D.FindPoint (findPoint) where

import OpenSolid.Bag qualified as Bag
import OpenSolid.Bag3D qualified as Bag3D
import OpenSolid.Bisection qualified as Bisection
import OpenSolid.Curve3D qualified as Curve3D
import OpenSolid.List qualified as List
import OpenSolid.NewtonRaphson2D qualified as NewtonRaphson2D
import OpenSolid.NonEmpty qualified as NonEmpty
import OpenSolid.Point3D (Point3D)
import OpenSolid.Prelude
import OpenSolid.Queue qualified as Queue
import OpenSolid.Region2D qualified as Region2D
import OpenSolid.Surface3D (Surface3D)
import OpenSolid.Surface3D qualified as Surface3D
import OpenSolid.Surface3D.Edge qualified as Surface3D.Edge
import OpenSolid.Surface3D.Pin qualified as Surface3D.Pin
import OpenSolid.Surface3D.Segment qualified as Segment
import OpenSolid.SurfacePoint3D (SurfacePoint3D)
import OpenSolid.SurfacePoint3D qualified as SurfacePoint3D
import OpenSolid.UvBag (UvBag)
import OpenSolid.UvBag qualified as UvBag
import OpenSolid.UvBounds (UvBounds, data UvBounds)
import OpenSolid.UvPoint (UvPoint, data UvPoint)
import OpenSolid.UvRegion qualified as UvRegion

findPoint :: Tolerance Meters => Point3D space -> Surface3D space -> List (SurfacePoint3D space)
findPoint point surface
  | not (point ^ Surface3D.bounds surface) = []
  | otherwise =
      case findBoundarySolutions point surface of
        NonEmpty boundarySolutions -> NonEmpty.toList boundarySolutions
        [] -> List.maybe (findInteriorSolution point surface)

findBoundarySolutions ::
  Tolerance Meters =>
  Point3D space ->
  Surface3D space ->
  List (SurfacePoint3D space)
findBoundarySolutions point surface = do
  let poleSolutions =
        Surface3D.poles surface -- Get all surface poles
          & Bag3D.filter (^ point) (^ point) -- Filter down to the ones that touch the given point
          & Bag.project @UvBounds -- Convert to a UV-space set
  let edgeSolutions =
        Surface3D.edges surface -- Get all surface edges
          & Bag3D.filterBounds (^ point) -- Filter out ones that definitely don't touch the given point
          & List.combine (findEdgeSolutions poleSolutions point) -- Try to find the given point on each edge
          & UvBag.pack -- Pack into a bag to find duplicates efficiently
          & UvBag.uniqueItems -- Filter out duplicate solutions
  let toSurfacePoint uvPoint = SurfacePoint3D.Pin $ Surface3D.Pin.with {uvPoint, point}
  UvBag.toListOf SurfacePoint3D.Pole poleSolutions <> List.map toSurfacePoint edgeSolutions

findEdgeSolutions ::
  Tolerance Meters =>
  UvBag (Surface3D.Pole space) ->
  Point3D space ->
  Surface3D.Edge space ->
  List UvPoint
findEdgeSolutions poleSolutions point edge =
  Curve3D.findPoint point (Surface3D.Edge.curve edge)
    & List.filterMap \tValue -> do
      let uvPoint = Surface3D.Edge.uvCurve edge @ tValue
      if unitless (uvPoint ^ poleSolutions) then Nothing else Just uvPoint

data UniqueSolution = UniqueSolution deriving (Eq)

findInteriorSolution ::
  Tolerance Meters =>
  Point3D space ->
  Surface3D space ->
  Maybe (SurfacePoint3D space)
findInteriorSolution point surface = do
  let (du, dv) = Surface3D.partialDerivatives surface
  let newtonRaphsonFunction =
        NewtonRaphson2D.function3D \uvPoint ->
          (# surface @ uvPoint - point, du @ uvPoint, dv @ uvPoint #)
  let domain = Surface3D.domain surface
  let isDistant segment = not (point ^ Segment.range segment)
  let isExterior uvRange =
        UvRegion.classifyBounds uvRange domain == Resolved Region2D.ExteriorBounds
  let resolvedUniqueness segment
        | isDistant segment || isExterior segment.domain = Resolved Nothing
        | Segment.isMonotonic segment = Resolved (Just UniqueSolution)
        | Segment.isDegenerate segment = Resolved (Just UniqueSolution)
        | otherwise = Unresolved
  let candidates =
        Surface3D.searchTree surface
          & Bisection.resolve UvBag.empty resolvedUniqueness
  let isSolution uvPoint = surface @ uvPoint ~= point
  let isInterior uvPoint = UvRegion.classifyPoint uvPoint domain == Region2D.InteriorPoint
  let isInteriorSolution uvPoint = isSolution uvPoint && isInterior uvPoint
  let resolvedSolution UniqueSolution segment
        | isDistant segment || isExterior segment.domain = Resolved Nothing
        | otherwise = do
            let UvBounds uRange vRange = segment.domain
            (uValue, vValue) <- NewtonRaphson2D.solveIn uRange vRange newtonRaphsonFunction
            let uvPoint = UvPoint uValue vValue
            let surfacePoint = SurfacePoint3D.Pin $ Surface3D.Pin.with {uvPoint, point}
            Resolved (if isInteriorSolution uvPoint then Just surfacePoint else Nothing)
  Bisection.find resolvedSolution (Queue.fromBag candidates)
