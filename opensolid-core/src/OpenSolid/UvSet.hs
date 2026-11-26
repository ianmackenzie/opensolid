module OpenSolid.UvSet
  ( UvSet
  , build
  , bounds
  , clusters
  , domainClusters
  )
where

import OpenSolid.Bounded (Bounded)
import OpenSolid.Prelude
import OpenSolid.Set (Set)
import OpenSolid.Set2D qualified as Set2D
import OpenSolid.UvBounds (UvBounds)

type UvSet item = Set UvBounds item

build :: Bounded item UvBounds => NonEmpty item -> UvSet item
build = Set2D.build

bounds :: UvSet item -> UvBounds
bounds = Set2D.bounds

clusters ::
  (UvBounds -> UvBounds -> Bool) ->
  (item -> item -> Bool) ->
  UvSet item ->
  NonEmpty (NonEmpty item)
clusters = Set2D.clusters

domainClusters :: UvSet item -> NonEmpty (NonEmpty item)
domainClusters = clusters (unitless (^)) (\_ _ -> True)
