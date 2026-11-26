module OpenSolid.Intersection
  ( Intersection (..)
  , Problem (..)
  , solveInterior
  )
where

import OpenSolid.Bag (Bag)
import OpenSolid.Bag qualified as Bag
import OpenSolid.Bisection qualified as Bisection
import OpenSolid.List qualified as List
import OpenSolid.Prelude
import OpenSolid.Queue (Queue)
import OpenSolid.Queue qualified as Queue

class Intersection constraint a b result | a b -> constraint, a b -> result where
  intersection :: constraint => a -> b -> result

data Problem solution where
  Problem ::
    Bisection.Segment segment domain =>
    { boundaryTangentSubdomains :: Bag domain boundarySegment
    , boundaryCrossingSubdomains :: Bag domain boundarySegment
    , searchTree :: segment
    , resolveTangent :: segment -> Fuzzy (Maybe tangentTag)
    , resolveCrossing :: segment -> Fuzzy (Maybe crossingTag)
    , solveTangent :: Queue (Bisection.Tagged tangentTag segment) -> List solution
    , solveCrossing :: Queue (Bisection.Tagged crossingTag segment) -> List solution
    } ->
    Problem solution

solveInterior :: Problem solution -> List solution
solveInterior
  Problem
    { boundaryTangentSubdomains
    , boundaryCrossingSubdomains
    , searchTree
    , resolveTangent
    , solveTangent
    , resolveCrossing
    , solveCrossing
    } = do
    let allTangentClusters = Bisection.resolvedClusters Bag.empty resolveTangent searchTree
    let candidateTangentClusters =
          allTangentClusters & List.filter (not . Bisection.touching boundaryTangentSubdomains)
    let tangentIntersections = List.combine (solveTangent . Queue.fromSet) candidateTangentClusters
    let tangentExclusions = Bag.aggregate (List.map Bag.full allTangentClusters)
    let allCrossingClusters =
          Bisection.resolvedClusters tangentExclusions resolveCrossing searchTree
    let candidateCrossingClusters =
          allCrossingClusters & List.filter (not . Bisection.touching boundaryCrossingSubdomains)
    let crossingIntersections = List.combine (solveCrossing . Queue.fromSet) candidateCrossingClusters
    List.concat [tangentIntersections, crossingIntersections]
