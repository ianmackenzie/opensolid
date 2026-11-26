-- Needed for SetField class:
-- GHC will explicitly specify the otherwise-ambiguous 'name' parameter
-- whenever it generates setField calls
{-# LANGUAGE AllowAmbiguousTypes #-}

module OpenSolid.Struct
  ( type (:::) ((:::))
  , SetField (setField)
  , struct
  )
where

import GHC.OverloadedLabels (IsLabel (fromLabel))
import GHC.Records (HasField (getField))
import GHC.TypeLits (KnownSymbol, Symbol)
import Prelude (type (~))

----- Parameter type -----

newtype (name :: Symbol) ::: value where
  (:::) :: forall name -> value -> name ::: value

infix 0 :::

----- Overloaded label support -----

instance
  (KnownSymbol name1, name1 ~ name2, value1 ~ value2) =>
  IsLabel name1 (value1 -> name2 ::: value2)
  where
  fromLabel = (name1 :::)

----- SetField class -----

class SetField (name :: Symbol) value input output | name value input -> output where
  setField :: value -> input -> output

----- Single parameter field access -----

instance HasField name (name ::: value) value where
  {-# INLINE getField #-}
  getField (_ ::: value) = value

----- Two parameters field access -----

instance
  HasField
    name1
    (name1 ::: value1, name2 ::: value2)
    value1
  where
  {-# INLINE getField #-}
  getField (_ ::: value, _) = value

instance
  HasField
    name2
    (name1 ::: value1, name2 ::: value2)
    value2
  where
  {-# INLINE getField #-}
  getField (_, _ ::: value) = value

----- Three parameters field access -----

instance
  HasField
    name1
    (name1 ::: value1, name2 ::: value2, name3 ::: value3)
    value1
  where
  {-# INLINE getField #-}
  getField (_ ::: value, _, _) = value

instance
  HasField
    name2
    (name1 ::: value1, name2 ::: value2, name3 ::: value3)
    value2
  where
  {-# INLINE getField #-}
  getField (_, _ ::: value, _) = value

instance
  HasField
    name3
    (name1 ::: value1, name2 ::: value2, name3 ::: value3)
    value3
  where
  {-# INLINE getField #-}
  getField (_, _, _ ::: value) = value

----- Four parameters field access -----

instance
  HasField
    name1
    (name1 ::: value1, name2 ::: value2, name3 ::: value3, name4 ::: value4)
    value1
  where
  {-# INLINE getField #-}
  getField (_ ::: value, _, _, _) = value

instance
  HasField
    name2
    (name1 ::: value1, name2 ::: value2, name3 ::: value3, name4 ::: value4)
    value2
  where
  {-# INLINE getField #-}
  getField (_, _ ::: value, _, _) = value

instance
  HasField
    name3
    (name1 ::: value1, name2 ::: value2, name3 ::: value3, name4 ::: value4)
    value3
  where
  {-# INLINE getField #-}
  getField (_, _, _ ::: value, _) = value

instance
  HasField
    name4
    (name1 ::: value1, name2 ::: value2, name3 ::: value3, name4 ::: value4)
    value4
  where
  {-# INLINE getField #-}
  getField (_, _, _, _ ::: value) = value

----- Five parameters field access -----

instance
  HasField
    name1
    (name1 ::: value1, name2 ::: value2, name3 ::: value3, name4 ::: value4, name5 ::: value5)
    value1
  where
  {-# INLINE getField #-}
  getField (_ ::: value, _, _, _, _) = value

instance
  HasField
    name2
    (name1 ::: value1, name2 ::: value2, name3 ::: value3, name4 ::: value4, name5 ::: value5)
    value2
  where
  {-# INLINE getField #-}
  getField (_, _ ::: value, _, _, _) = value

instance
  HasField
    name3
    (name1 ::: value1, name2 ::: value2, name3 ::: value3, name4 ::: value4, name5 ::: value5)
    value3
  where
  {-# INLINE getField #-}
  getField (_, _, _ ::: value, _, _) = value

instance
  HasField
    name4
    (name1 ::: value1, name2 ::: value2, name3 ::: value3, name4 ::: value4, name5 ::: value5)
    value4
  where
  {-# INLINE getField #-}
  getField (_, _, _, _ ::: value, _) = value

instance
  HasField
    name5
    (name1 ::: value1, name2 ::: value2, name3 ::: value3, name4 ::: value4, name5 ::: value5)
    value5
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _ ::: value) = value

----- Six parameters field access -----

instance
  HasField
    name1
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    )
    value1
  where
  {-# INLINE getField #-}
  getField (_ ::: value, _, _, _, _, _) = value

instance
  HasField
    name2
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    )
    value2
  where
  {-# INLINE getField #-}
  getField (_, _ ::: value, _, _, _, _) = value

instance
  HasField
    name3
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    )
    value3
  where
  {-# INLINE getField #-}
  getField (_, _, _ ::: value, _, _, _) = value

instance
  HasField
    name4
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    )
    value4
  where
  {-# INLINE getField #-}
  getField (_, _, _, _ ::: value, _, _) = value

instance
  HasField
    name5
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    )
    value5
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _ ::: value, _) = value

instance
  HasField
    name6
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    )
    value6
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _ ::: value) = value

----- Seven parameters field access -----

instance
  HasField
    name1
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    )
    value1
  where
  {-# INLINE getField #-}
  getField (_ ::: value, _, _, _, _, _, _) = value

instance
  HasField
    name2
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    )
    value2
  where
  {-# INLINE getField #-}
  getField (_, _ ::: value, _, _, _, _, _) = value

instance
  HasField
    name3
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    )
    value3
  where
  {-# INLINE getField #-}
  getField (_, _, _ ::: value, _, _, _, _) = value

instance
  HasField
    name4
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    )
    value4
  where
  {-# INLINE getField #-}
  getField (_, _, _, _ ::: value, _, _, _) = value

instance
  HasField
    name5
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    )
    value5
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _ ::: value, _, _) = value

instance
  HasField
    name6
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    )
    value6
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _ ::: value, _) = value

instance
  HasField
    name7
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    )
    value7
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _, _ ::: value) = value

----- Eight parameters field access -----

instance
  HasField
    name1
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    )
    value1
  where
  {-# INLINE getField #-}
  getField (_ ::: value, _, _, _, _, _, _, _) = value

instance
  HasField
    name2
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    )
    value2
  where
  {-# INLINE getField #-}
  getField (_, _ ::: value, _, _, _, _, _, _) = value

instance
  HasField
    name3
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    )
    value3
  where
  {-# INLINE getField #-}
  getField (_, _, _ ::: value, _, _, _, _, _) = value

instance
  HasField
    name4
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    )
    value4
  where
  {-# INLINE getField #-}
  getField (_, _, _, _ ::: value, _, _, _, _) = value

instance
  HasField
    name5
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    )
    value5
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _ ::: value, _, _, _) = value

instance
  HasField
    name6
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    )
    value6
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _ ::: value, _, _) = value

instance
  HasField
    name7
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    )
    value7
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _, _ ::: value, _) = value

instance
  HasField
    name8
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    )
    value8
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _, _, _ ::: value) = value

----- Nine parameters field access -----

instance
  HasField
    name1
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    )
    value1
  where
  {-# INLINE getField #-}
  getField (_ ::: value, _, _, _, _, _, _, _, _) = value

instance
  HasField
    name2
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    )
    value2
  where
  {-# INLINE getField #-}
  getField (_, _ ::: value, _, _, _, _, _, _, _) = value

instance
  HasField
    name3
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    )
    value3
  where
  {-# INLINE getField #-}
  getField (_, _, _ ::: value, _, _, _, _, _, _) = value

instance
  HasField
    name4
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    )
    value4
  where
  {-# INLINE getField #-}
  getField (_, _, _, _ ::: value, _, _, _, _, _) = value

instance
  HasField
    name5
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    )
    value5
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _ ::: value, _, _, _, _) = value

instance
  HasField
    name6
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    )
    value6
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _ ::: value, _, _, _) = value

instance
  HasField
    name7
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    )
    value7
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _, _ ::: value, _, _) = value

instance
  HasField
    name8
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    )
    value8
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _, _, _ ::: value, _) = value

instance
  HasField
    name9
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    )
    value9
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _, _, _, _ ::: value) = value

----- Ten parameters field access -----

instance
  HasField
    name1
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    )
    value1
  where
  {-# INLINE getField #-}
  getField (_ ::: value, _, _, _, _, _, _, _, _, _) = value

instance
  HasField
    name2
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    )
    value2
  where
  {-# INLINE getField #-}
  getField (_, _ ::: value, _, _, _, _, _, _, _, _) = value

instance
  HasField
    name3
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    )
    value3
  where
  {-# INLINE getField #-}
  getField (_, _, _ ::: value, _, _, _, _, _, _, _) = value

instance
  HasField
    name4
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    )
    value4
  where
  {-# INLINE getField #-}
  getField (_, _, _, _ ::: value, _, _, _, _, _, _) = value

instance
  HasField
    name5
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    )
    value5
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _ ::: value, _, _, _, _, _) = value

instance
  HasField
    name6
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    )
    value6
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _ ::: value, _, _, _, _) = value

instance
  HasField
    name7
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    )
    value7
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _, _ ::: value, _, _, _) = value

instance
  HasField
    name8
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    )
    value8
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _, _, _ ::: value, _, _) = value

instance
  HasField
    name9
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    )
    value9
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _, _, _, _ ::: value, _) = value

instance
  HasField
    name10
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    )
    value10
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _, _, _, _, _ ::: value) = value

----- Eleven parameters field access -----

instance
  HasField
    name1
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    )
    value1
  where
  {-# INLINE getField #-}
  getField (_ ::: value, _, _, _, _, _, _, _, _, _, _) = value

instance
  HasField
    name2
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    )
    value2
  where
  {-# INLINE getField #-}
  getField (_, _ ::: value, _, _, _, _, _, _, _, _, _) = value

instance
  HasField
    name3
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    )
    value3
  where
  {-# INLINE getField #-}
  getField (_, _, _ ::: value, _, _, _, _, _, _, _, _) = value

instance
  HasField
    name4
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    )
    value4
  where
  {-# INLINE getField #-}
  getField (_, _, _, _ ::: value, _, _, _, _, _, _, _) = value

instance
  HasField
    name5
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    )
    value5
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _ ::: value, _, _, _, _, _, _) = value

instance
  HasField
    name6
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    )
    value6
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _ ::: value, _, _, _, _, _) = value

instance
  HasField
    name7
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    )
    value7
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _, _ ::: value, _, _, _, _) = value

instance
  HasField
    name8
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    )
    value8
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _, _, _ ::: value, _, _, _) = value

instance
  HasField
    name9
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    )
    value9
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _, _, _, _ ::: value, _, _) = value

instance
  HasField
    name10
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    )
    value10
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _, _, _, _, _ ::: value, _) = value

instance
  HasField
    name11
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    )
    value11
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _, _, _, _, _, _ ::: value) = value

----- Twelve parameters field access -----

instance
  HasField
    name1
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    )
    value1
  where
  {-# INLINE getField #-}
  getField (_ ::: value, _, _, _, _, _, _, _, _, _, _, _) = value

instance
  HasField
    name2
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    )
    value2
  where
  {-# INLINE getField #-}
  getField (_, _ ::: value, _, _, _, _, _, _, _, _, _, _) = value

instance
  HasField
    name3
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    )
    value3
  where
  {-# INLINE getField #-}
  getField (_, _, _ ::: value, _, _, _, _, _, _, _, _, _) = value

instance
  HasField
    name4
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    )
    value4
  where
  {-# INLINE getField #-}
  getField (_, _, _, _ ::: value, _, _, _, _, _, _, _, _) = value

instance
  HasField
    name5
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    )
    value5
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _ ::: value, _, _, _, _, _, _, _) = value

instance
  HasField
    name6
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    )
    value6
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _ ::: value, _, _, _, _, _, _) = value

instance
  HasField
    name7
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    )
    value7
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _, _ ::: value, _, _, _, _, _) = value

instance
  HasField
    name8
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    )
    value8
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _, _, _ ::: value, _, _, _, _) = value

instance
  HasField
    name9
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    )
    value9
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _, _, _, _ ::: value, _, _, _) = value

instance
  HasField
    name10
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    )
    value10
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _, _, _, _, _ ::: value, _, _) = value

instance
  HasField
    name11
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    )
    value11
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _, _, _, _, _, _ ::: value, _) = value

instance
  HasField
    name12
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    )
    value12
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _, _, _, _, _, _, _ ::: value) = value

----- Thirteen parameters field access -----

instance
  HasField
    name1
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    )
    value1
  where
  {-# INLINE getField #-}
  getField (_ ::: value, _, _, _, _, _, _, _, _, _, _, _, _) = value

instance
  HasField
    name2
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    )
    value2
  where
  {-# INLINE getField #-}
  getField (_, _ ::: value, _, _, _, _, _, _, _, _, _, _, _) = value

instance
  HasField
    name3
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    )
    value3
  where
  {-# INLINE getField #-}
  getField (_, _, _ ::: value, _, _, _, _, _, _, _, _, _, _) = value

instance
  HasField
    name4
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    )
    value4
  where
  {-# INLINE getField #-}
  getField (_, _, _, _ ::: value, _, _, _, _, _, _, _, _, _) = value

instance
  HasField
    name5
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    )
    value5
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _ ::: value, _, _, _, _, _, _, _, _) = value

instance
  HasField
    name6
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    )
    value6
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _ ::: value, _, _, _, _, _, _, _) = value

instance
  HasField
    name7
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    )
    value7
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _, _ ::: value, _, _, _, _, _, _) = value

instance
  HasField
    name8
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    )
    value8
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _, _, _ ::: value, _, _, _, _, _) = value

instance
  HasField
    name9
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    )
    value9
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _, _, _, _ ::: value, _, _, _, _) = value

instance
  HasField
    name10
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    )
    value10
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _, _, _, _, _ ::: value, _, _, _) = value

instance
  HasField
    name11
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    )
    value11
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _, _, _, _, _, _ ::: value, _, _) = value

instance
  HasField
    name12
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    )
    value12
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _, _, _, _, _, _, _ ::: value, _) = value

instance
  HasField
    name13
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    )
    value13
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _, _, _, _, _, _, _, _ ::: value) = value

----- Fourteen parameters field access -----

instance
  HasField
    name1
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    , name14 ::: value14
    )
    value1
  where
  {-# INLINE getField #-}
  getField (_ ::: value, _, _, _, _, _, _, _, _, _, _, _, _, _) = value

instance
  HasField
    name2
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    , name14 ::: value14
    )
    value2
  where
  {-# INLINE getField #-}
  getField (_, _ ::: value, _, _, _, _, _, _, _, _, _, _, _, _) = value

instance
  HasField
    name3
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    , name14 ::: value14
    )
    value3
  where
  {-# INLINE getField #-}
  getField (_, _, _ ::: value, _, _, _, _, _, _, _, _, _, _, _) = value

instance
  HasField
    name4
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    , name14 ::: value14
    )
    value4
  where
  {-# INLINE getField #-}
  getField (_, _, _, _ ::: value, _, _, _, _, _, _, _, _, _, _) = value

instance
  HasField
    name5
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    , name14 ::: value14
    )
    value5
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _ ::: value, _, _, _, _, _, _, _, _, _) = value

instance
  HasField
    name6
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    , name14 ::: value14
    )
    value6
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _ ::: value, _, _, _, _, _, _, _, _) = value

instance
  HasField
    name7
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    , name14 ::: value14
    )
    value7
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _, _ ::: value, _, _, _, _, _, _, _) = value

instance
  HasField
    name8
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    , name14 ::: value14
    )
    value8
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _, _, _ ::: value, _, _, _, _, _, _) = value

instance
  HasField
    name9
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    , name14 ::: value14
    )
    value9
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _, _, _, _ ::: value, _, _, _, _, _) = value

instance
  HasField
    name10
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    , name14 ::: value14
    )
    value10
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _, _, _, _, _ ::: value, _, _, _, _) = value

instance
  HasField
    name11
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    , name14 ::: value14
    )
    value11
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _, _, _, _, _, _ ::: value, _, _, _) = value

instance
  HasField
    name12
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    , name14 ::: value14
    )
    value12
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _, _, _, _, _, _, _ ::: value, _, _) = value

instance
  HasField
    name13
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    , name14 ::: value14
    )
    value13
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _, _, _, _, _, _, _, _ ::: value, _) = value

instance
  HasField
    name14
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    , name14 ::: value14
    )
    value14
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _, _, _, _, _, _, _, _, _ ::: value) = value

----- Fifteen parameters field access -----

instance
  HasField
    name1
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    , name14 ::: value14
    , name15 ::: value15
    )
    value1
  where
  {-# INLINE getField #-}
  getField (_ ::: value, _, _, _, _, _, _, _, _, _, _, _, _, _, _) = value

instance
  HasField
    name2
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    , name14 ::: value14
    , name15 ::: value15
    )
    value2
  where
  {-# INLINE getField #-}
  getField (_, _ ::: value, _, _, _, _, _, _, _, _, _, _, _, _, _) = value

instance
  HasField
    name3
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    , name14 ::: value14
    , name15 ::: value15
    )
    value3
  where
  {-# INLINE getField #-}
  getField (_, _, _ ::: value, _, _, _, _, _, _, _, _, _, _, _, _) = value

instance
  HasField
    name4
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    , name14 ::: value14
    , name15 ::: value15
    )
    value4
  where
  {-# INLINE getField #-}
  getField (_, _, _, _ ::: value, _, _, _, _, _, _, _, _, _, _, _) = value

instance
  HasField
    name5
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    , name14 ::: value14
    , name15 ::: value15
    )
    value5
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _ ::: value, _, _, _, _, _, _, _, _, _, _) = value

instance
  HasField
    name6
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    , name14 ::: value14
    , name15 ::: value15
    )
    value6
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _ ::: value, _, _, _, _, _, _, _, _, _) = value

instance
  HasField
    name7
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    , name14 ::: value14
    , name15 ::: value15
    )
    value7
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _, _ ::: value, _, _, _, _, _, _, _, _) = value

instance
  HasField
    name8
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    , name14 ::: value14
    , name15 ::: value15
    )
    value8
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _, _, _ ::: value, _, _, _, _, _, _, _) = value

instance
  HasField
    name9
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    , name14 ::: value14
    , name15 ::: value15
    )
    value9
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _, _, _, _ ::: value, _, _, _, _, _, _) = value

instance
  HasField
    name10
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    , name14 ::: value14
    , name15 ::: value15
    )
    value10
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _, _, _, _, _ ::: value, _, _, _, _, _) = value

instance
  HasField
    name11
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    , name14 ::: value14
    , name15 ::: value15
    )
    value11
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _, _, _, _, _, _ ::: value, _, _, _, _) = value

instance
  HasField
    name12
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    , name14 ::: value14
    , name15 ::: value15
    )
    value12
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _, _, _, _, _, _, _ ::: value, _, _, _) = value

instance
  HasField
    name13
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    , name14 ::: value14
    , name15 ::: value15
    )
    value13
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _, _, _, _, _, _, _, _ ::: value, _, _) = value

instance
  HasField
    name14
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    , name14 ::: value14
    , name15 ::: value15
    )
    value14
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _, _, _, _, _, _, _, _, _ ::: value, _) = value

instance
  HasField
    name15
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    , name14 ::: value14
    , name15 ::: value15
    )
    value15
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _, _, _, _, _, _, _, _, _, _ ::: value) = value

----- Sixteen parameters field access -----

instance
  HasField
    name1
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    , name14 ::: value14
    , name15 ::: value15
    , name16 ::: value16
    )
    value1
  where
  {-# INLINE getField #-}
  getField (_ ::: value, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _) = value

instance
  HasField
    name2
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    , name14 ::: value14
    , name15 ::: value15
    , name16 ::: value16
    )
    value2
  where
  {-# INLINE getField #-}
  getField (_, _ ::: value, _, _, _, _, _, _, _, _, _, _, _, _, _, _) = value

instance
  HasField
    name3
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    , name14 ::: value14
    , name15 ::: value15
    , name16 ::: value16
    )
    value3
  where
  {-# INLINE getField #-}
  getField (_, _, _ ::: value, _, _, _, _, _, _, _, _, _, _, _, _, _) = value

instance
  HasField
    name4
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    , name14 ::: value14
    , name15 ::: value15
    , name16 ::: value16
    )
    value4
  where
  {-# INLINE getField #-}
  getField (_, _, _, _ ::: value, _, _, _, _, _, _, _, _, _, _, _, _) = value

instance
  HasField
    name5
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    , name14 ::: value14
    , name15 ::: value15
    , name16 ::: value16
    )
    value5
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _ ::: value, _, _, _, _, _, _, _, _, _, _, _) = value

instance
  HasField
    name6
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    , name14 ::: value14
    , name15 ::: value15
    , name16 ::: value16
    )
    value6
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _ ::: value, _, _, _, _, _, _, _, _, _, _) = value

instance
  HasField
    name7
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    , name14 ::: value14
    , name15 ::: value15
    , name16 ::: value16
    )
    value7
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _, _ ::: value, _, _, _, _, _, _, _, _, _) = value

instance
  HasField
    name8
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    , name14 ::: value14
    , name15 ::: value15
    , name16 ::: value16
    )
    value8
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _, _, _ ::: value, _, _, _, _, _, _, _, _) = value

instance
  HasField
    name9
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    , name14 ::: value14
    , name15 ::: value15
    , name16 ::: value16
    )
    value9
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _, _, _, _ ::: value, _, _, _, _, _, _, _) = value

instance
  HasField
    name10
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    , name14 ::: value14
    , name15 ::: value15
    , name16 ::: value16
    )
    value10
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _, _, _, _, _ ::: value, _, _, _, _, _, _) = value

instance
  HasField
    name11
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    , name14 ::: value14
    , name15 ::: value15
    , name16 ::: value16
    )
    value11
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _, _, _, _, _, _ ::: value, _, _, _, _, _) = value

instance
  HasField
    name12
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    , name14 ::: value14
    , name15 ::: value15
    , name16 ::: value16
    )
    value12
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _, _, _, _, _, _, _ ::: value, _, _, _, _) = value

instance
  HasField
    name13
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    , name14 ::: value14
    , name15 ::: value15
    , name16 ::: value16
    )
    value13
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _, _, _, _, _, _, _, _ ::: value, _, _, _) = value

instance
  HasField
    name14
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    , name14 ::: value14
    , name15 ::: value15
    , name16 ::: value16
    )
    value14
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _, _, _, _, _, _, _, _, _ ::: value, _, _) = value

instance
  HasField
    name15
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    , name14 ::: value14
    , name15 ::: value15
    , name16 ::: value16
    )
    value15
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _, _, _, _, _, _, _, _, _, _ ::: value, _) = value

instance
  HasField
    name16
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    , name14 ::: value14
    , name15 ::: value15
    , name16 ::: value16
    )
    value16
  where
  {-# INLINE getField #-}
  getField (_, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _ ::: value) = value

----- Struct construction -----

struct :: ()
struct = ()

instance SetField name1 value1 () (name1 ::: value1) where
  setField value1 () = (name1 ::: value1)

instance SetField name2 value2 (name1 ::: value1) (name1 ::: value1, name2 ::: value2) where
  setField value2 param1 = (param1, name2 ::: value2)

instance
  SetField
    name3
    value3
    (name1 ::: value1, name2 ::: value2)
    (name1 ::: value1, name2 ::: value2, name3 ::: value3)
  where
  setField value3 (param1, param2) = (param1, param2, name3 ::: value3)

instance
  SetField
    name4
    value4
    (name1 ::: value1, name2 ::: value2, name3 ::: value3)
    (name1 ::: value1, name2 ::: value2, name3 ::: value3, name4 ::: value4)
  where
  setField value4 (param1, param2, param3) = (param1, param2, param3, name4 ::: value4)

instance
  SetField
    name5
    value5
    (name1 ::: value1, name2 ::: value2, name3 ::: value3, name4 ::: value4)
    (name1 ::: value1, name2 ::: value2, name3 ::: value3, name4 ::: value4, name5 ::: value5)
  where
  setField value5 (param1, param2, param3, param4) =
    (param1, param2, param3, param4, name5 ::: value5)

instance
  SetField
    name6
    value6
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    )
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    )
  where
  setField value6 (param1, param2, param3, param4, param5) =
    (param1, param2, param3, param4, param5, name6 ::: value6)

instance
  SetField
    name7
    value7
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    )
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    )
  where
  setField value7 (param1, param2, param3, param4, param5, param6) =
    (param1, param2, param3, param4, param5, param6, name7 ::: value7)

instance
  SetField
    name8
    value8
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    )
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    )
  where
  setField value8 (param1, param2, param3, param4, param5, param6, param7) =
    (param1, param2, param3, param4, param5, param6, param7, name8 ::: value8)

instance
  SetField
    name9
    value9
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    )
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    )
  where
  setField value9 (param1, param2, param3, param4, param5, param6, param7, param8) =
    (param1, param2, param3, param4, param5, param6, param7, param8, name9 ::: value9)

instance
  SetField
    name10
    value10
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    )
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    )
  where
  setField value10 (param1, param2, param3, param4, param5, param6, param7, param8, param9) =
    (param1, param2, param3, param4, param5, param6, param7, param8, param9, name10 ::: value10)

instance
  SetField
    name11
    value11
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    )
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    )
  where
  setField value11 (param1, param2, param3, param4, param5, param6, param7, param8, param9, param10) =
    (param1, param2, param3, param4, param5, param6, param7, param8, param9, param10, name11 ::: value11)

instance
  SetField
    name12
    value12
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    )
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    )
  where
  setField value12 (param1, param2, param3, param4, param5, param6, param7, param8, param9, param10, param11) =
    (param1, param2, param3, param4, param5, param6, param7, param8, param9, param10, param11, name12 ::: value12)

instance
  SetField
    name13
    value13
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    )
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    )
  where
  setField value13 (param1, param2, param3, param4, param5, param6, param7, param8, param9, param10, param11, param12) =
    (param1, param2, param3, param4, param5, param6, param7, param8, param9, param10, param11, param12, name13 ::: value13)

instance
  SetField
    name14
    value14
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    )
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    , name14 ::: value14
    )
  where
  setField value14 (param1, param2, param3, param4, param5, param6, param7, param8, param9, param10, param11, param12, param13) =
    (param1, param2, param3, param4, param5, param6, param7, param8, param9, param10, param11, param12, param13, name14 ::: value14)

instance
  SetField
    name15
    value15
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    , name14 ::: value14
    )
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    , name14 ::: value14
    , name15 ::: value15
    )
  where
  setField value15 (param1, param2, param3, param4, param5, param6, param7, param8, param9, param10, param11, param12, param13, param14) =
    (param1, param2, param3, param4, param5, param6, param7, param8, param9, param10, param11, param12, param13, param14, name15 ::: value15)

instance
  SetField
    name16
    value16
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    , name14 ::: value14
    , name15 ::: value15
    )
    ( name1 ::: value1
    , name2 ::: value2
    , name3 ::: value3
    , name4 ::: value4
    , name5 ::: value5
    , name6 ::: value6
    , name7 ::: value7
    , name8 ::: value8
    , name9 ::: value9
    , name10 ::: value10
    , name11 ::: value11
    , name12 ::: value12
    , name13 ::: value13
    , name14 ::: value14
    , name15 ::: value15
    , name16 ::: value16
    )
  where
  setField value16 (param1, param2, param3, param4, param5, param6, param7, param8, param9, param10, param11, param12, param13, param14, param15) =
    (param1, param2, param3, param4, param5, param6, param7, param8, param9, param10, param11, param12, param13, param14, param15, name16 ::: value16)

----- Function calls -----

instance
  (name ~ name1, value ~ value1) =>
  SetField name value (name1 ::: value1 -> result) result
  where
  {-# INLINE setField #-}
  setField value function = function (name ::: value)

instance
  (name ~ name1, value ~ value1) =>
  SetField
    name
    value
    ((name1 ::: value1, name2 ::: value2) -> result)
    (name2 ::: value2 -> result)
  where
  {-# INLINE setField #-}
  setField value function param2 = function (name ::: value, param2)

instance
  (name ~ name1, value ~ value1) =>
  SetField
    name
    value
    ((name1 ::: value1, name2 ::: value2, name3 ::: value3) -> result)
    ((name2 ::: value2, name3 ::: value3) -> result)
  where
  {-# INLINE setField #-}
  setField value function (param2, param3) = function (name ::: value, param2, param3)

instance
  (name ~ name1, value ~ value1) =>
  SetField
    name
    value
    ((name1 ::: value1, name2 ::: value2, name3 ::: value3, name4 ::: value4) -> result)
    ((name2 ::: value2, name3 ::: value3, name4 ::: value4) -> result)
  where
  {-# INLINE setField #-}
  setField value function (param2, param3, param4) =
    function (name ::: value, param2, param3, param4)

instance
  (name ~ name1, value ~ value1) =>
  SetField
    name
    value
    ( ( name1 ::: value1
      , name2 ::: value2
      , name3 ::: value3
      , name4 ::: value4
      , name5 ::: value5
      ) ->
      result
    )
    ( ( name2 ::: value2
      , name3 ::: value3
      , name4 ::: value4
      , name5 ::: value5
      ) ->
      result
    )
  where
  {-# INLINE setField #-}
  setField value function (param2, param3, param4, param5) =
    function (name ::: value, param2, param3, param4, param5)

instance
  (name ~ name1, value ~ value1) =>
  SetField
    name
    value
    ( ( name1 ::: value1
      , name2 ::: value2
      , name3 ::: value3
      , name4 ::: value4
      , name5 ::: value5
      , name6 ::: value6
      ) ->
      result
    )
    ( ( name2 ::: value2
      , name3 ::: value3
      , name4 ::: value4
      , name5 ::: value5
      , name6 ::: value6
      ) ->
      result
    )
  where
  {-# INLINE setField #-}
  setField value function (param2, param3, param4, param5, param6) =
    function (name ::: value, param2, param3, param4, param5, param6)

instance
  (name ~ name1, value ~ value1) =>
  SetField
    name
    value
    ( ( name1 ::: value1
      , name2 ::: value2
      , name3 ::: value3
      , name4 ::: value4
      , name5 ::: value5
      , name6 ::: value6
      , name7 ::: value7
      ) ->
      result
    )
    ( ( name2 ::: value2
      , name3 ::: value3
      , name4 ::: value4
      , name5 ::: value5
      , name6 ::: value6
      , name7 ::: value7
      ) ->
      result
    )
  where
  {-# INLINE setField #-}
  setField value function (param2, param3, param4, param5, param6, param7) =
    function (name ::: value, param2, param3, param4, param5, param6, param7)

instance
  (name ~ name1, value ~ value1) =>
  SetField
    name
    value
    ( ( name1 ::: value1
      , name2 ::: value2
      , name3 ::: value3
      , name4 ::: value4
      , name5 ::: value5
      , name6 ::: value6
      , name7 ::: value7
      , name8 ::: value8
      ) ->
      result
    )
    ( ( name2 ::: value2
      , name3 ::: value3
      , name4 ::: value4
      , name5 ::: value5
      , name6 ::: value6
      , name7 ::: value7
      , name8 ::: value8
      ) ->
      result
    )
  where
  {-# INLINE setField #-}
  setField value function (param2, param3, param4, param5, param6, param7, param8) =
    function (name ::: value, param2, param3, param4, param5, param6, param7, param8)

instance
  (name ~ name1, value ~ value1) =>
  SetField
    name
    value
    ( ( name1 ::: value1
      , name2 ::: value2
      , name3 ::: value3
      , name4 ::: value4
      , name5 ::: value5
      , name6 ::: value6
      , name7 ::: value7
      , name8 ::: value8
      , name9 ::: value9
      ) ->
      result
    )
    ( ( name2 ::: value2
      , name3 ::: value3
      , name4 ::: value4
      , name5 ::: value5
      , name6 ::: value6
      , name7 ::: value7
      , name8 ::: value8
      , name9 ::: value9
      ) ->
      result
    )
  where
  {-# INLINE setField #-}
  setField value function (param2, param3, param4, param5, param6, param7, param8, param9) =
    function (name ::: value, param2, param3, param4, param5, param6, param7, param8, param9)

instance
  (name ~ name1, value ~ value1) =>
  SetField
    name
    value
    ( ( name1 ::: value1
      , name2 ::: value2
      , name3 ::: value3
      , name4 ::: value4
      , name5 ::: value5
      , name6 ::: value6
      , name7 ::: value7
      , name8 ::: value8
      , name9 ::: value9
      , name10 ::: value10
      ) ->
      result
    )
    ( ( name2 ::: value2
      , name3 ::: value3
      , name4 ::: value4
      , name5 ::: value5
      , name6 ::: value6
      , name7 ::: value7
      , name8 ::: value8
      , name9 ::: value9
      , name10 ::: value10
      ) ->
      result
    )
  where
  {-# INLINE setField #-}
  setField value function (param2, param3, param4, param5, param6, param7, param8, param9, param10) =
    function (name ::: value, param2, param3, param4, param5, param6, param7, param8, param9, param10)

instance
  (name ~ name1, value ~ value1) =>
  SetField
    name
    value
    ( ( name1 ::: value1
      , name2 ::: value2
      , name3 ::: value3
      , name4 ::: value4
      , name5 ::: value5
      , name6 ::: value6
      , name7 ::: value7
      , name8 ::: value8
      , name9 ::: value9
      , name10 ::: value10
      , name11 ::: value11
      ) ->
      result
    )
    ( ( name2 ::: value2
      , name3 ::: value3
      , name4 ::: value4
      , name5 ::: value5
      , name6 ::: value6
      , name7 ::: value7
      , name8 ::: value8
      , name9 ::: value9
      , name10 ::: value10
      , name11 ::: value11
      ) ->
      result
    )
  where
  {-# INLINE setField #-}
  setField value function (param2, param3, param4, param5, param6, param7, param8, param9, param10, param11) =
    function (name ::: value, param2, param3, param4, param5, param6, param7, param8, param9, param10, param11)

instance
  (name ~ name1, value ~ value1) =>
  SetField
    name
    value
    ( ( name1 ::: value1
      , name2 ::: value2
      , name3 ::: value3
      , name4 ::: value4
      , name5 ::: value5
      , name6 ::: value6
      , name7 ::: value7
      , name8 ::: value8
      , name9 ::: value9
      , name10 ::: value10
      , name11 ::: value11
      , name12 ::: value12
      ) ->
      result
    )
    ( ( name2 ::: value2
      , name3 ::: value3
      , name4 ::: value4
      , name5 ::: value5
      , name6 ::: value6
      , name7 ::: value7
      , name8 ::: value8
      , name9 ::: value9
      , name10 ::: value10
      , name11 ::: value11
      , name12 ::: value12
      ) ->
      result
    )
  where
  {-# INLINE setField #-}
  setField value function (param2, param3, param4, param5, param6, param7, param8, param9, param10, param11, param12) =
    function (name ::: value, param2, param3, param4, param5, param6, param7, param8, param9, param10, param11, param12)

instance
  (name ~ name1, value ~ value1) =>
  SetField
    name
    value
    ( ( name1 ::: value1
      , name2 ::: value2
      , name3 ::: value3
      , name4 ::: value4
      , name5 ::: value5
      , name6 ::: value6
      , name7 ::: value7
      , name8 ::: value8
      , name9 ::: value9
      , name10 ::: value10
      , name11 ::: value11
      , name12 ::: value12
      , name13 ::: value13
      ) ->
      result
    )
    ( ( name2 ::: value2
      , name3 ::: value3
      , name4 ::: value4
      , name5 ::: value5
      , name6 ::: value6
      , name7 ::: value7
      , name8 ::: value8
      , name9 ::: value9
      , name10 ::: value10
      , name11 ::: value11
      , name12 ::: value12
      , name13 ::: value13
      ) ->
      result
    )
  where
  {-# INLINE setField #-}
  setField value function (param2, param3, param4, param5, param6, param7, param8, param9, param10, param11, param12, param13) =
    function (name ::: value, param2, param3, param4, param5, param6, param7, param8, param9, param10, param11, param12, param13)

instance
  (name ~ name1, value ~ value1) =>
  SetField
    name
    value
    ( ( name1 ::: value1
      , name2 ::: value2
      , name3 ::: value3
      , name4 ::: value4
      , name5 ::: value5
      , name6 ::: value6
      , name7 ::: value7
      , name8 ::: value8
      , name9 ::: value9
      , name10 ::: value10
      , name11 ::: value11
      , name12 ::: value12
      , name13 ::: value13
      , name14 ::: value14
      ) ->
      result
    )
    ( ( name2 ::: value2
      , name3 ::: value3
      , name4 ::: value4
      , name5 ::: value5
      , name6 ::: value6
      , name7 ::: value7
      , name8 ::: value8
      , name9 ::: value9
      , name10 ::: value10
      , name11 ::: value11
      , name12 ::: value12
      , name13 ::: value13
      , name14 ::: value14
      ) ->
      result
    )
  where
  {-# INLINE setField #-}
  setField value function (param2, param3, param4, param5, param6, param7, param8, param9, param10, param11, param12, param13, param14) =
    function (name ::: value, param2, param3, param4, param5, param6, param7, param8, param9, param10, param11, param12, param13, param14)

instance
  (name ~ name1, value ~ value1) =>
  SetField
    name
    value
    ( ( name1 ::: value1
      , name2 ::: value2
      , name3 ::: value3
      , name4 ::: value4
      , name5 ::: value5
      , name6 ::: value6
      , name7 ::: value7
      , name8 ::: value8
      , name9 ::: value9
      , name10 ::: value10
      , name11 ::: value11
      , name12 ::: value12
      , name13 ::: value13
      , name14 ::: value14
      , name15 ::: value15
      ) ->
      result
    )
    ( ( name2 ::: value2
      , name3 ::: value3
      , name4 ::: value4
      , name5 ::: value5
      , name6 ::: value6
      , name7 ::: value7
      , name8 ::: value8
      , name9 ::: value9
      , name10 ::: value10
      , name11 ::: value11
      , name12 ::: value12
      , name13 ::: value13
      , name14 ::: value14
      , name15 ::: value15
      ) ->
      result
    )
  where
  {-# INLINE setField #-}
  setField value function (param2, param3, param4, param5, param6, param7, param8, param9, param10, param11, param12, param13, param14, param15) =
    function (name ::: value, param2, param3, param4, param5, param6, param7, param8, param9, param10, param11, param12, param13, param14, param15)

instance
  (name ~ name1, value ~ value1) =>
  SetField
    name
    value
    ( ( name1 ::: value1
      , name2 ::: value2
      , name3 ::: value3
      , name4 ::: value4
      , name5 ::: value5
      , name6 ::: value6
      , name7 ::: value7
      , name8 ::: value8
      , name9 ::: value9
      , name10 ::: value10
      , name11 ::: value11
      , name12 ::: value12
      , name13 ::: value13
      , name14 ::: value14
      , name15 ::: value15
      , name16 ::: value16
      ) ->
      result
    )
    ( ( name2 ::: value2
      , name3 ::: value3
      , name4 ::: value4
      , name5 ::: value5
      , name6 ::: value6
      , name7 ::: value7
      , name8 ::: value8
      , name9 ::: value9
      , name10 ::: value10
      , name11 ::: value11
      , name12 ::: value12
      , name13 ::: value13
      , name14 ::: value14
      , name15 ::: value15
      , name16 ::: value16
      ) ->
      result
    )
  where
  {-# INLINE setField #-}
  setField value function (param2, param3, param4, param5, param6, param7, param8, param9, param10, param11, param12, param13, param14, param15, param16) =
    function (name ::: value, param2, param3, param4, param5, param6, param7, param8, param9, param10, param11, param12, param13, param14, param15, param16)
