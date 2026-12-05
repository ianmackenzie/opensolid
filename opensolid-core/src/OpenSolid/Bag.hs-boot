module OpenSolid.Bag (Bag (Empty, Full)) where

import {-# SOURCE #-} OpenSolid.Set (Set)

data Bag b a = Empty | Full (Set b a)
