module OpenSolid.Set
  ( Set (..)
  , Bounds
  , size
  , bounds
  , leaf
  , node
  , build
  , linear
  , aggregate
  , flatten
  , extend
  , map
  , mapWithIndex
  , reverseMap
  , project
  , combine
  , combineWithIndex
  , toNonEmpty
  , toNonEmptyOf
  , toNonEmptyWithIndex
  , toList
  , toListOf
  , toListWithIndex
  , filter
  , filterBounds
  , filterItems
  , filterMap
  , filterMapItems
  , any
  , anyBounds
  , anyItem
  , all
  , allBounds
  , allItems
  , pairwiseFilter
  , pairwiseFilterBounds
  , pairwiseFilterItems
  , pairwiseFilterMap
  , pairwiseFilterMapItems
  , pairwiseFilterWithIndices
  , pairwiseFilterMapWithIndices
  , pairwiseAny
  , pairwiseAnyBounds
  , pairwiseAnyItems
  , clusters
  , uniqueItems
  , foldr
  , foldl
  )
where

import Data.Coerce (Coercible)
import Data.Coerce qualified
import Data.Foldable1 qualified
import Data.Graph qualified as Graph
import Data.List.NonEmpty qualified
import Data.Proxy (Proxy (Proxy))
import Data.Semigroup qualified
import {-# SOURCE #-} OpenSolid.Bag (Bag)
import {-# SOURCE #-} OpenSolid.Bag qualified as Bag
import OpenSolid.Bounded (Bounded)
import OpenSolid.Bounded qualified as Bounded
import OpenSolid.List qualified as List
import OpenSolid.Maybe qualified as Maybe
import OpenSolid.NonEmpty qualified as NonEmpty
import OpenSolid.Prelude
import OpenSolid.Set.Bounds (Bounds)
import OpenSolid.Set.Bounds qualified as Set.Bounds
import OpenSolid.Units qualified as Units
import Prelude qualified

data Set b a where
  Leaf :: {leafBounds :: b, leafItem :: a} -> Set b a
  Node :: {nodeBounds :: b, nodeSize :: Int, children :: NonEmpty (Set b a)} -> Set b a

instance b1 ~ b2 => Bounded (Set b1 a) b2 where
  {-# INLINE bounds #-}
  bounds = bounds

deriving instance (Show b, Show a) => Show (Set b a)

instance Foldable (Set b) where
  foldl = foldl
  foldr = foldr

instance Bounds b => Semigroup (Set b a) where
  sconcat = node

instance
  (Units.Coercion b1 b2, Units.Coercion a1 a2, Coercible b1 b2, Coercible a1 a2) =>
  Units.Coercion (Set b1 a1) (Set b2 a2)
  where
  coerce = Data.Coerce.coerce

instance At (Set b a) Int a where
  set @ index =
    case get index set of
      Just item -> item
      Nothing -> error "Index out of bounds"

instance
  ( Intersects b c units1
  , Intersects a c units2
  , units1 ~ units2
  ) =>
  Intersects (Set b a) c units1
  where
  set ^ value = set & any (^ value) (^ value)

instance
  ( Intersects c b units1
  , Intersects c a units2
  , units1 ~ units2
  ) =>
  Intersects c (Set b a) units1
  where
  value ^ set = set & any (value ^) (value ^)

get :: Int -> Set b a -> Maybe a
get index set = case set of
  Node {children} -> getInChildren index children
  Leaf {leafItem} -> if index == 0 then Just leafItem else Nothing

getInChildren :: Int -> NonEmpty (Set b a) -> Maybe a
getInChildren index (first :| rest) = do
  let firstSize = size first
  if index < firstSize
    then get index first
    else case rest of
      NonEmpty remaining -> getInChildren (index - firstSize) remaining
      [] -> Nothing

size :: Set b a -> Int
size set = case set of
  Leaf {} -> 1
  Node {nodeSize} -> nodeSize

bounds :: Set b a -> b
bounds set = case set of
  Node {nodeBounds} -> nodeBounds
  Leaf {leafBounds} -> leafBounds

leaf :: Bounded a b => a -> Set b a
leaf item = Leaf (Bounded.bounds item) item

node :: Bounds b => NonEmpty (Set b a) -> Set b a
node (NonEmpty.One child) = child
node children =
  Node
    { nodeBounds = Set.Bounds.aggregateOf bounds children
    , nodeSize = NonEmpty.sumOf size children
    , children
    }

node2 :: Bounds b => Set b a -> Set b a -> Set b a
node2 left right = node (NonEmpty.two left right)

build :: (Bounded a b, Bounds b) => NonEmpty a -> Set b a
build items = aggregate (NonEmpty.map leaf items)

linear :: (Bounded a b, Bounds b) => NonEmpty a -> Set b a
linear items = buildLinear (NonEmpty.map leaf items)

buildLinear :: Bounds b => NonEmpty (Set b a) -> Set b a
buildLinear sets =
  case reduceLinear sets of
    NonEmpty.One set -> set
    reduced -> buildLinear reduced

reduceLinear :: Bounds b => NonEmpty (Set b a) -> NonEmpty (Set b a)
reduceLinear (first :| []) = NonEmpty.one first
reduceLinear (first :| second : []) = NonEmpty.one (node2 first second)
reduceLinear (first :| second : NonEmpty rest) =
  NonEmpty.push (node2 first second) (reduceLinear rest)

aggregate :: forall b a. Bounds b => NonEmpty (Set b a) -> Set b a
aggregate subsets = do
  let dimension = Set.Bounds.dimension @b Proxy
  let count = NonEmpty.length subsets
  node (split dimension count subsets 0)

-- Given a non-empty (possibly large) list of 'leaf' sets,
-- construct a fixed number of subsets suitable for use as node children:
-- 2 subsets in dimension 1, 4 subsets in dimension 2, 8 subsets in dimension 3, etc.
split :: Bounds b => Int -> Int -> NonEmpty (Set b a) -> Int -> NonEmpty (Set b a)
split dimension count subsets dimensionIndex
  | count == 1 = subsets -- Can't split a one-element list, so just return it
  | dimensionIndex == dimension =
      -- We've run out of dimensions to split by,
      -- so create a new node from the current list of subsets
      -- (adding a level to the tree, and restarting the splitting process within the new node)
      NonEmpty.one (node (split dimension count subsets 0))
  | otherwise = assert (count >= 2) do
      -- Split the given list into two sublists based on sorting by the current dimension index
      let sorted = NonEmpty.sortBy (Set.Bounds.sortValue dimensionIndex . bounds) subsets
      let leftSize = count // 2
      let rightSize = count - leftSize
      let (leftSubsets, rightSubsets) = splitAtIndex leftSize sorted
      -- Recursively split each sublist based on the remaining dimension indices
      -- (e.g. after splitting based on X, recursively split sublists based on Y and then Z)
      let leftSubgroups = split dimension leftSize leftSubsets (dimensionIndex + 1)
      let rightSubgroups = split dimension rightSize rightSubsets (dimensionIndex + 1)
      leftSubgroups <> rightSubgroups

splitAtIndex :: Int -> NonEmpty a -> (NonEmpty a, NonEmpty a)
splitAtIndex index nonEmpty =
  case Data.List.NonEmpty.splitAt index nonEmpty of
    (NonEmpty first, NonEmpty second) -> (first, second)
    _ -> error "Bad split index in Set.split"

flatten :: Set b (Set b a) -> Set b a
flatten set = case set of
  Leaf {leafItem} -> leafItem
  Node {nodeBounds, children} -> do
    let flattenedChildren = NonEmpty.map flatten children
    Node
      { nodeBounds -- Flattening subsets shouldn't change the overall bounds, so no need to recompute
      , nodeSize = NonEmpty.sumOf size flattenedChildren
      , children = flattenedChildren
      }

extend :: Bounds b => Set b a -> Bag b a -> Set b a
extend set Bag.Empty = set
extend set1 (Bag.Full set2) = node2 set1 set2

map :: (Bounded a2 b2, Bounds b2) => (a1 -> a2) -> Set b1 a1 -> Set b2 a2
map function set = mapWithIndex (const function) set

project :: (Bounds b2, Bounded a b2) => Set b1 a -> Set b2 a
project = map id

mapWithIndex :: (Bounded a2 b2, Bounds b2) => (Int -> a1 -> a2) -> Set b1 a1 -> Set b2 a2
mapWithIndex function = combineWithIndex \index item -> leaf (function index item)

reverseMap :: (Bounded a2 b2, Bounds b2) => (a1 -> a2) -> Set b1 a1 -> Set b2 a2
reverseMap function set = case set of
  Leaf {leafItem} -> leaf (function leafItem)
  Node {nodeSize, children} -> do
    let reverseMappedChildren = NonEmpty.reverseMap (reverseMap function) children
    Node
      { nodeBounds = Set.Bounds.aggregateOf bounds reverseMappedChildren
      , nodeSize
      , children = reverseMappedChildren
      }

combine :: Semigroup s => (a -> s) -> Set b a -> s
combine function set = case set of
  Leaf {leafItem} -> function leafItem
  Node {children} -> Data.Semigroup.sconcat (NonEmpty.map (combine function) children)

combineWithIndex :: Semigroup s => (Int -> a -> s) -> Set b a -> s
combineWithIndex function set = combineWithIndexImpl 0 function set

combineWithIndexImpl :: Semigroup s => Int -> (Int -> a -> s) -> Set b a -> s
combineWithIndexImpl startIndex function set = case set of
  Leaf {leafItem} -> function startIndex leafItem
  Node {children} ->
    Data.Semigroup.sconcat (combineNonEmptyChildrenWithIndex startIndex function children)

combineNonEmptyChildrenWithIndex ::
  Semigroup s =>
  Int ->
  (Int -> a -> s) ->
  NonEmpty (Set b a) ->
  NonEmpty s
combineNonEmptyChildrenWithIndex startIndex function (first :| rest) = do
  let firstCombined = combineWithIndexImpl startIndex function first
  let restCombined = combineChildrenWithIndex (startIndex + size first) function rest
  firstCombined :| restCombined

combineChildrenWithIndex ::
  Semigroup s =>
  Int ->
  (Int -> a -> s) ->
  List (Set b a) ->
  List s
combineChildrenWithIndex _ _ [] = []
combineChildrenWithIndex startIndex function (NonEmpty children) =
  NonEmpty.toList (combineNonEmptyChildrenWithIndex startIndex function children)

foldr :: (a -> acc -> acc) -> acc -> Set b a -> acc
foldr function init set = case set of
  Leaf {leafItem} -> function leafItem init
  Node {children} -> Prelude.foldr (Prelude.flip (foldr function)) init children

foldl :: (acc -> a -> acc) -> acc -> Set b a -> acc
foldl function init set = case set of
  Leaf {leafItem} -> function init leafItem
  Node {children} -> Prelude.foldl (foldl function) init children

toNonEmpty :: Set b a -> NonEmpty a
toNonEmpty = toNonEmptyOf id

toNonEmptyOf :: (a1 -> a2) -> Set b a1 -> NonEmpty a2
toNonEmptyOf function = toNonEmptyWithIndex (const function)

toNonEmptyWithIndex :: (Int -> a1 -> a2) -> Set b a1 -> NonEmpty a2
toNonEmptyWithIndex = toNonEmptyImpl 0

toNonEmptyImpl :: Int -> (Int -> a1 -> a2) -> Set b a1 -> NonEmpty a2
toNonEmptyImpl startIndex function set = case set of
  Leaf {leafItem} -> NonEmpty.one (function startIndex leafItem)
  Node {children} -> childrenToNonEmpty startIndex function children

childrenToNonEmpty :: Int -> (Int -> a1 -> a2) -> NonEmpty (Set b a1) -> NonEmpty a2
childrenToNonEmpty startIndex function children = case children of
  child :| [] -> toNonEmptyImpl startIndex function child
  first :| NonEmpty rest ->
    childrenToNonEmpty (startIndex + size first) function rest
      & prependToNonEmpty startIndex function first

prependToNonEmpty :: Int -> (Int -> a1 -> a2) -> Set b a1 -> NonEmpty a2 -> NonEmpty a2
prependToNonEmpty startIndex function set = case set of
  Leaf {leafItem} -> NonEmpty.push (function startIndex leafItem)
  Node {children} -> prependChildrenToNonEmpty startIndex function children

prependChildrenToNonEmpty ::
  Int ->
  (Int -> a1 -> a2) ->
  NonEmpty (Set b a1) ->
  NonEmpty a2 ->
  NonEmpty a2
prependChildrenToNonEmpty startIndex function children accumulated = case children of
  child :| [] -> accumulated & prependToNonEmpty startIndex function child
  first :| NonEmpty rest ->
    accumulated
      & prependChildrenToNonEmpty (startIndex + size first) function rest
      & prependToNonEmpty startIndex function first

toList :: Set b a -> List a
toList = NonEmpty.toList . toNonEmpty

toListOf :: (a1 -> a2) -> Set b a1 -> List a2
toListOf function = NonEmpty.toList . toNonEmptyOf function

toListWithIndex :: (Int -> a1 -> a2) -> Set b a1 -> List a2
toListWithIndex function = NonEmpty.toList . toNonEmptyWithIndex function

toBag :: Maybe (Set b a) -> Bag b a
toBag Nothing = Bag.Empty
toBag (Just set) = Bag.Full set

filter :: Bounds b => (b -> Bool) -> (a -> Bool) -> Set b a -> Bag b a
filter boundsPredicate itemPredicate set =
  toBag (filterImpl boundsPredicate itemPredicate set)

filterImpl :: Bounds b => (b -> Bool) -> (a -> Bool) -> Set b a -> Maybe (Set b a)
filterImpl boundsPredicate itemPredicate set = case set of
  Leaf {leafBounds, leafItem} ->
    if boundsPredicate leafBounds && itemPredicate leafItem then Just set else Nothing
  Node {nodeBounds, children} ->
    if boundsPredicate nodeBounds
      then case NonEmpty.filterMap (filterImpl boundsPredicate itemPredicate) children of
        NonEmpty filteredChildren -> Just (node filteredChildren)
        [] -> Nothing
      else Nothing

filterBounds :: Bounds b => (b -> Bool) -> Set b a -> Bag b a
filterBounds predicate = filter predicate (const True)

filterItems :: Bounds b => (a -> Bool) -> Set b a -> Bag b a
filterItems predicate = filter (const True) predicate

filterMap ::
  (Bounded a2 b2, Bounds b2) =>
  (b1 -> Bool) ->
  (a1 -> Maybe a2) ->
  Set b1 a1 ->
  Bag b2 a2
filterMap boundsPredicate itemFunction set =
  toBag (filterMapImpl boundsPredicate itemFunction set)

filterMapImpl ::
  (Bounded a2 b2, Bounds b2) =>
  (b1 -> Bool) ->
  (a1 -> Maybe a2) ->
  Set b1 a1 ->
  Maybe (Set b2 a2)
filterMapImpl boundsPredicate itemFunction set = case set of
  Leaf {leafBounds, leafItem} ->
    if boundsPredicate leafBounds
      then Maybe.map leaf (itemFunction leafItem)
      else Nothing
  Node {nodeBounds, children} ->
    if boundsPredicate nodeBounds
      then case NonEmpty.filterMap (filterMapImpl boundsPredicate itemFunction) children of
        NonEmpty filteredChildren -> Just (node filteredChildren)
        [] -> Nothing
      else Nothing

filterMapItems :: (Bounded a2 b2, Bounds b2) => (a1 -> Maybe a2) -> Set b1 a1 -> Bag b2 a2
filterMapItems function = filterMap (const True) function

any :: (b -> Bool) -> (a -> Bool) -> Set b a -> Bool
any boundsPredicate itemPredicate set = case set of
  Leaf {leafBounds, leafItem} ->
    boundsPredicate leafBounds && itemPredicate leafItem
  Node {nodeBounds, children} ->
    boundsPredicate nodeBounds && NonEmpty.any (any boundsPredicate itemPredicate) children

anyBounds :: (b -> Bool) -> Set b a -> Bool
anyBounds predicate set = case set of
  Leaf {leafBounds} -> predicate leafBounds
  Node {nodeBounds, children} -> predicate nodeBounds && NonEmpty.any (anyBounds predicate) children

anyItem :: (a -> Bool) -> Set b a -> Bool
anyItem predicate set = case set of
  Leaf {leafItem} -> predicate leafItem
  Node {children} -> NonEmpty.any (anyItem predicate) children

all :: (b -> Bool) -> (a -> Bool) -> Set b a -> Bool
all boundsPredicate itemPredicate set = case set of
  Leaf {leafBounds, leafItem} ->
    boundsPredicate leafBounds && itemPredicate leafItem
  Node {nodeBounds, children} ->
    boundsPredicate nodeBounds && NonEmpty.all (all boundsPredicate itemPredicate) children

allBounds :: (b -> Bool) -> Set b a -> Bool
allBounds predicate = all predicate (const True)

allItems :: (a -> Bool) -> Set b a -> Bool
allItems predicate = all (const True) predicate

pairwiseAny :: (b1 -> b2 -> Bool) -> (a1 -> a2 -> Bool) -> Set b1 a1 -> Set b2 a2 -> Bool
pairwiseAny boundsPredicate itemPredicate set1 set2 =
  not (List.isEmpty (pairwiseFilter boundsPredicate itemPredicate set1 set2))

pairwiseAnyBounds :: (b1 -> b2 -> Bool) -> Set b1 a1 -> Set b2 a2 -> Bool
pairwiseAnyBounds predicate = pairwiseAny predicate (\_ _ -> True)

pairwiseAnyItems :: (a1 -> a2 -> Bool) -> Set b1 a1 -> Set b2 a2 -> Bool
pairwiseAnyItems predicate = pairwiseAny (\_ _ -> True) predicate

pairwiseFilter ::
  (b1 -> b2 -> Bool) ->
  (a1 -> a2 -> Bool) ->
  Set b1 a1 ->
  Set b2 a2 ->
  List (a1, a2)
pairwiseFilter boundsPredicate itemPredicate set1 set2 = do
  let callback item1 item2 = if itemPredicate item1 item2 then Just (item1, item2) else Nothing
  pairwiseFilterMap boundsPredicate callback set1 set2

pairwiseFilterBounds ::
  (b1 -> b2 -> Bool) ->
  Set b1 a1 ->
  Set b2 a2 ->
  List (a1, a2)
pairwiseFilterBounds predicate = pairwiseFilter predicate (\_ _ -> True)

pairwiseFilterItems ::
  (a1 -> a2 -> Bool) ->
  Set b1 a1 ->
  Set b2 a2 ->
  List (a1, a2)
pairwiseFilterItems predicate = pairwiseFilter (\_ _ -> True) predicate

pairwiseFilterMap ::
  (b1 -> b2 -> Bool) ->
  (a1 -> a2 -> Maybe a3) ->
  Set b1 a1 ->
  Set b2 a2 ->
  List a3
pairwiseFilterMap boundsPredicate callback set1 set2 =
  pairwiseFilterMapWithIndices boundsPredicate (\_ _ item1 item2 -> callback item1 item2) set1 set2

pairwiseFilterMapItems ::
  (a1 -> a2 -> Maybe a3) ->
  Set b1 a1 ->
  Set b2 a2 ->
  List a3
pairwiseFilterMapItems function = pairwiseFilterMap (\_ _ -> True) function

pairwiseFilterWithIndices ::
  (b1 -> b2 -> Bool) ->
  (Int -> Int -> a1 -> a2 -> Bool) ->
  Set b1 a1 ->
  Set b2 a2 ->
  List (a1, a2)
pairwiseFilterWithIndices boundsPredicate itemPredicate set1 set2 = do
  let callback index1 index2 item1 item2 =
        if itemPredicate index1 index2 item1 item2 then Just (item1, item2) else Nothing
  pairwiseFilterMapWithIndices boundsPredicate callback set1 set2

pairwiseFilterMapWithIndices ::
  (b1 -> b2 -> Bool) ->
  (Int -> Int -> a1 -> a2 -> Maybe a3) ->
  Set b1 a1 ->
  Set b2 a2 ->
  List a3
pairwiseFilterMapWithIndices boundsPredicate callback set1 set2 =
  pairwiseFilterMapWithIndices11 0 0 boundsPredicate callback set1 set2 []

pairwiseFilterMapWithIndices11 ::
  Int ->
  Int ->
  (b1 -> b2 -> Bool) ->
  (Int -> Int -> a1 -> a2 -> Maybe a3) ->
  Set b1 a1 ->
  Set b2 a2 ->
  List a3 ->
  List a3
pairwiseFilterMapWithIndices11 startIndex1 startIndex2 boundsPredicate callback set1 set2 =
  if not (boundsPredicate (bounds set1) (bounds set2))
    then id
    else case (set1, set2) of
      (Leaf {}, Leaf {}) ->
        case callback startIndex1 startIndex2 set1.leafItem set2.leafItem of
          Just result -> (result :)
          Nothing -> id
      (Leaf {}, Node {children = sets2}) ->
        pairwiseFilterMapWithIndices1N startIndex1 startIndex2 boundsPredicate callback set1 sets2
      (Node {children = sets1}, Leaf {}) ->
        pairwiseFilterMapWithIndicesN1 startIndex1 startIndex2 boundsPredicate callback sets1 set2
      (Node {children = sets1}, Node {children = sets2}) ->
        pairwiseFilterMapWithIndicesNN startIndex1 startIndex2 boundsPredicate callback sets1 sets2

pairwiseFilterMapWithIndices1N ::
  Int ->
  Int ->
  (b1 -> b2 -> Bool) ->
  (Int -> Int -> a1 -> a2 -> Maybe a3) ->
  Set b1 a1 ->
  NonEmpty (Set b2 a2) ->
  List a3 ->
  List a3
pairwiseFilterMapWithIndices1N
  startIndex1
  startIndex2
  boundsPredicate
  callback
  set1
  sets2
  accumulated =
    case sets2 of
      set2 :| [] ->
        accumulated
          & pairwiseFilterMapWithIndices11 startIndex1 startIndex2 boundsPredicate callback set1 set2
      first2 :| NonEmpty rest2 -> do
        let restIndex2 = startIndex2 + size first2
        accumulated
          & pairwiseFilterMapWithIndices1N startIndex1 restIndex2 boundsPredicate callback set1 rest2
          & pairwiseFilterMapWithIndices11 startIndex1 startIndex2 boundsPredicate callback set1 first2

pairwiseFilterMapWithIndicesN1 ::
  Int ->
  Int ->
  (b1 -> b2 -> Bool) ->
  (Int -> Int -> a1 -> a2 -> Maybe a3) ->
  NonEmpty (Set b1 a1) ->
  Set b2 a2 ->
  List a3 ->
  List a3
pairwiseFilterMapWithIndicesN1
  startIndex1
  startIndex2
  boundsPredicate
  callback
  sets1
  set2
  accumulated =
    case sets1 of
      set1 :| [] ->
        accumulated
          & pairwiseFilterMapWithIndices11 startIndex1 startIndex2 boundsPredicate callback set1 set2
      first1 :| NonEmpty rest1 -> do
        let restIndex1 = startIndex1 + size first1
        accumulated
          & pairwiseFilterMapWithIndicesN1 restIndex1 startIndex2 boundsPredicate callback rest1 set2
          & pairwiseFilterMapWithIndices11 startIndex1 startIndex2 boundsPredicate callback first1 set2

pairwiseFilterMapWithIndicesNN ::
  Int ->
  Int ->
  (b1 -> b2 -> Bool) ->
  (Int -> Int -> a1 -> a2 -> Maybe a3) ->
  NonEmpty (Set b1 a1) ->
  NonEmpty (Set b2 a2) ->
  List a3 ->
  List a3
pairwiseFilterMapWithIndicesNN
  startIndex1
  startIndex2
  boundsPredicate
  callback
  sets1
  sets2
  accumulated =
    case sets1 of
      set1 :| [] ->
        accumulated
          & pairwiseFilterMapWithIndices1N startIndex1 startIndex2 boundsPredicate callback set1 sets2
      first1 :| NonEmpty rest1 -> do
        let restIndex1 = startIndex1 + size first1
        accumulated
          & pairwiseFilterMapWithIndicesNN restIndex1 startIndex2 boundsPredicate callback rest1 sets2
          & pairwiseFilterMapWithIndices1N startIndex1 startIndex2 boundsPredicate callback first1 sets2

clusters :: Bounds b => (b -> b -> Bool) -> (a -> a -> Bool) -> Set b a -> NonEmpty (NonEmpty a)
clusters boundsPredicate itemPredicate set = do
  let callback index1 index2 item1 item2 =
        if index1 /= index2 && itemPredicate item1 item2
          then Just (index1, index2)
          else Nothing
  let edges = pairwiseFilterMapWithIndices boundsPredicate callback set set
  let graph = Graph.buildG (0, size set - 1) edges
  case Graph.components graph of
    NonEmpty components -> NonEmpty.map (buildCluster set) components
    [] -> error "Should have at least one cluster (since sets cannot be empty)"

buildCluster :: Bounds b => Set b a -> Graph.Tree Int -> NonEmpty a
buildCluster set tree = NonEmpty.map (set @) (Data.Foldable1.toNonEmpty tree)

uniqueItems ::
  ( Bounds b
  , ApproximateEquality a units
  , Intersects b b units
  , Tolerance units
  ) =>
  Set b a ->
  NonEmpty a
uniqueItems set = do
  let equalItemClusters = clusters (^) (~=) set
  NonEmpty.map NonEmpty.first equalItemClusters
