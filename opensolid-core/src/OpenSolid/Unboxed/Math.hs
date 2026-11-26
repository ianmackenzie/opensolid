{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE UnliftedNewtypes #-}

module OpenSolid.Unboxed.Math
  ( Bool# (True#, False#)
  , Double#
  , Int#
  , data B#
  , Interval# (Interval##)
  , Vector2D# (Vector2D##)
  , Vector3D# (Vector3D##)
  , Vector4D# (Vector4D##)
  , Vector2I# (Vector2I##)
  , Vector3I# (Vector3I##)
  , Matrix2D# (Matrix2D##)
  , Matrix3D# (Matrix3D##)
  , Matrix4D# (Matrix4D##)
  , Matrix2I# (Matrix2I##)
  , Matrix3I# (Matrix3I##)
  , Matrix4I# (Matrix4I##)
  , Negation# (negate#)
  , Addition# ((+#))
  , Subtraction# ((-#))
  , Multiplication# ((*#))
  , Division# ((/#))
  , DotMultiplication# (dot#)
  , (==#)
  , (>#)
  , (<#)
  , (>=#)
  , (<=#)
  , equalWithin#
  , (&&#)
  , (||#)
  , ClampTo# (clampTo#)
  , Midpoint# (midpoint#)
  , Diameter# (diameter#)
  , Exclusion# (exclusion#)
  , inclusion#
  , Separation# (separation#)
  , overlap#
  , Intersects# (intersects#)
  , squared#
  , sqrt#
  , max#
  , min#
  , abs#
  , sin#
  , cos#
  , tan#
  , asin#
  , acos#
  , atan#
  , hypot2#
  , hypot3#
  , hull3#
  , hull4#
  , columns2D#
  , columns3D#
  , columns4D#
  , columns2I#
  , columns3I#
  , determinant2I#
  , determinant3I#
  , determinant2D#
  , determinant3D#
  , inverse2D#
  , inverse3D#
  , inverse4D#
  , inverse2I#
  , inverse3I#
  , interpolateFrom#
  , quadraticBezier#
  , cubicBezier#
  , quarticBezier#
  , quinticBezier#
  )
where

import GHC.Exts (Double#, Int#, TYPE)
import GHC.Exts qualified
import OpenSolid.Prelude

----- TYPES -----

newtype Bool# = Bool# Int#

pattern False# :: Bool#
pattern False# = Bool# 0#

pattern True# :: Bool#
pattern True# = Bool# 1#

{-# COMPLETE False#, True# #-}

{-# INLINE B# #-}
pattern B# :: Bool# -> Bool
pattern B# bool# <- (\case False -> False#; True -> True# -> bool#)
 where
  B# (Bool# value#) = GHC.Exts.isTrue# value#

newtype Interval# = I## (# Double#, Double# #)

{-# INLINE Interval## #-}
pattern Interval## :: Double# -> Double# -> Interval#
pattern Interval## low# high# <- I## (# low#, high# #)
 where
  Interval## a# b# =
    I## $ case (# a# <=# b#, b# <=# a# #) of
      (# True#, False# #) -> (# a#, b# #)
      (# False#, True# #) -> (# b#, a# #)
      -- Values are equal so either order would work
      (# True#, True# #) -> (# a#, b# #)
      -- One of a or b must be NaN,
      -- so return an infinite bounds
      -- since we can't guarantee anything
      (# False#, False# #) -> (# -1.0## /# 0.0##, 1.0## /# 0.0## #)

{-# COMPLETE Interval## #-}

newtype Vector2D# = V2D## (# Double#, Double# #)

{-# INLINE Vector2D## #-}
pattern Vector2D## :: Double# -> Double# -> Vector2D#
pattern Vector2D## x# y# = V2D## (# x#, y# #)

{-# COMPLETE Vector2D## #-}

newtype Vector3D# = V3D## (# Double#, Double#, Double# #)

{-# INLINE Vector3D## #-}
pattern Vector3D## :: Double# -> Double# -> Double# -> Vector3D#
pattern Vector3D## r# f# u# = V3D## (# r#, f#, u# #)

{-# COMPLETE Vector3D## #-}

newtype Vector4D# = V4D## (# Double#, Double#, Double#, Double# #)

{-# INLINE Vector4D## #-}
pattern Vector4D## :: Double# -> Double# -> Double# -> Double# -> Vector4D#
pattern Vector4D## a# b# c# d# = V4D## (# a#, b#, c#, d# #)

{-# COMPLETE Vector4D## #-}

newtype Vector2I# = V2I## (# Interval#, Interval# #)

{-# INLINE Vector2I## #-}
pattern Vector2I## :: Interval# -> Interval# -> Vector2I#
pattern Vector2I## x# y# = V2I## (# x#, y# #)

{-# COMPLETE Vector2I## #-}

newtype Vector3I# = V3I## (# Interval#, Interval#, Interval# #)

{-# INLINE Vector3I## #-}
pattern Vector3I## :: Interval# -> Interval# -> Interval# -> Vector3I#
pattern Vector3I## r# f# u# = V3I## (# r#, f#, u# #)

{-# COMPLETE Vector3I## #-}

type Row2D# = (# Double#, Double# #)

newtype Matrix2D# = M2D## (# Row2D#, Row2D# #)

{-# INLINE Matrix2D## #-}
pattern Matrix2D## ::
  (# Double#, Double# #) ->
  (# Double#, Double# #) ->
  Matrix2D#
pattern Matrix2D## row1# row2# = M2D## (# row1#, row2# #)

{-# COMPLETE Matrix2D## #-}

type Row3D# = (# Double#, Double#, Double# #)

newtype Matrix3D# = M3D## (# Row3D#, Row3D#, Row3D# #)

{-# INLINE Matrix3D## #-}
pattern Matrix3D## ::
  (# Double#, Double#, Double# #) ->
  (# Double#, Double#, Double# #) ->
  (# Double#, Double#, Double# #) ->
  Matrix3D#
pattern Matrix3D## row1# row2# row3# = M3D## (# row1#, row2#, row3# #)

{-# COMPLETE Matrix3D## #-}

type Row4D# = (# Double#, Double#, Double#, Double# #)

newtype Matrix4D# = M4D## (# Row4D#, Row4D#, Row4D#, Row4D# #)

{-# INLINE Matrix4D## #-}
pattern Matrix4D## ::
  (# Double#, Double#, Double#, Double# #) ->
  (# Double#, Double#, Double#, Double# #) ->
  (# Double#, Double#, Double#, Double# #) ->
  (# Double#, Double#, Double#, Double# #) ->
  Matrix4D#
pattern Matrix4D## row1# row2# row3# row4# = M4D## (# row1#, row2#, row3#, row4# #)

{-# COMPLETE Matrix4D## #-}

type Row2I# = (# Interval#, Interval# #)

newtype Matrix2I# = M2I## (# Row2I#, Row2I# #)

{-# INLINE Matrix2I## #-}
pattern Matrix2I## ::
  (# Interval#, Interval# #) ->
  (# Interval#, Interval# #) ->
  Matrix2I#
pattern Matrix2I## row1# row2# = M2I## (# row1#, row2# #)

{-# COMPLETE Matrix2I## #-}

type Row3I# = (# Interval#, Interval#, Interval# #)

newtype Matrix3I# = M3I## (# Row3I#, Row3I#, Row3I# #)

{-# INLINE Matrix3I## #-}
pattern Matrix3I## ::
  (# Interval#, Interval#, Interval# #) ->
  (# Interval#, Interval#, Interval# #) ->
  (# Interval#, Interval#, Interval# #) ->
  Matrix3I#
pattern Matrix3I## row1# row2# row3# = M3I## (# row1#, row2#, row3# #)

{-# COMPLETE Matrix3I## #-}

type Row4I# = (# Interval#, Interval#, Interval#, Interval# #)

newtype Matrix4I# = M4I## (# Row4I#, Row4I#, Row4I#, Row4I# #)

{-# INLINE Matrix4I## #-}
pattern Matrix4I## ::
  (# Interval#, Interval#, Interval#, Interval# #) ->
  (# Interval#, Interval#, Interval#, Interval# #) ->
  (# Interval#, Interval#, Interval#, Interval# #) ->
  (# Interval#, Interval#, Interval#, Interval# #) ->
  Matrix4I#
pattern Matrix4I## row1# row2# row3# row4# = M4I## (# row1#, row2#, row3#, row4# #)

{-# COMPLETE Matrix4I## #-}

----- NEGATION -----

class Negation# (a :: TYPE rep) where
  negate# :: a -> a

instance Negation# Double# where
  {-# INLINE negate# #-}
  negate# = GHC.Exts.negateDouble#

instance Negation# Interval# where
  {-# INLINE negate# #-}
  negate# (I## (# low#, high# #)) = I## (# negate# high#, negate# low# #)

instance Negation# Vector2D# where
  {-# INLINE negate# #-}
  negate# (Vector2D## x# y#) = Vector2D## (negate# x#) (negate# y#)

instance Negation# Vector3D# where
  {-# INLINE negate# #-}
  negate# (Vector3D## r# f# u#) = Vector3D## (negate# r#) (negate# f#) (negate# u#)

instance Negation# Vector4D# where
  {-# INLINE negate# #-}
  negate# (Vector4D## a# b# c# d#) = Vector4D## (negate# a#) (negate# b#) (negate# c#) (negate# d#)

instance Negation# Vector2I# where
  {-# INLINE negate# #-}
  negate# (Vector2I## x# y#) = Vector2I## (negate# x#) (negate# y#)

instance Negation# Vector3I# where
  {-# INLINE negate# #-}
  negate# (Vector3I## r# f# u#) = Vector3I## (negate# r#) (negate# f#) (negate# u#)

----- ADDITION -----

class
  Addition# (lhs :: TYPE lhsRep) (rhs :: TYPE rhsRep) (result :: TYPE resultRep)
    | lhs rhs -> result
  where
  (+#) :: lhs -> rhs -> result

infixl 6 +#

instance Addition# Double# Double# Double# where
  {-# INLINE (+#) #-}
  (+#) = (GHC.Exts.+##)

instance Addition# Double# Interval# Interval# where
  {-# INLINE (+#) #-}
  value# +# Interval## low# high# = Interval## (value# +# low#) (value# +# high#)

instance Addition# Interval# Double# Interval# where
  {-# INLINE (+#) #-}
  Interval## low# high# +# value# = Interval## (low# +# value#) (high# +# value#)

instance Addition# Interval# Interval# Interval# where
  {-# INLINE (+#) #-}
  Interval## low1# high1# +# Interval## low2# high2# =
    Interval## (low1# +# low2#) (high1# +# high2#)

instance Addition# Vector2D# Vector2D# Vector2D# where
  {-# INLINE (+#) #-}
  Vector2D## x1# y1# +# Vector2D## x2# y2# = Vector2D## (x1# +# x2#) (y1# +# y2#)

instance Addition# Vector2D# Vector2I# Vector2I# where
  {-# INLINE (+#) #-}
  Vector2D## x1# y1# +# Vector2I## x2# y2# = Vector2I## (x1# +# x2#) (y1# +# y2#)

instance Addition# Vector2I# Vector2D# Vector2I# where
  {-# INLINE (+#) #-}
  Vector2I## x1# y1# +# Vector2D## x2# y2# = Vector2I## (x1# +# x2#) (y1# +# y2#)

instance Addition# Vector2I# Vector2I# Vector2I# where
  {-# INLINE (+#) #-}
  Vector2I## x1# y1# +# Vector2I## x2# y2# = Vector2I## (x1# +# x2#) (y1# +# y2#)

instance Addition# Vector3D# Vector3D# Vector3D# where
  {-# INLINE (+#) #-}
  Vector3D## r1# f1# u1# +# Vector3D## r2# f2# u2# =
    Vector3D## (r1# +# r2#) (f1# +# f2#) (u1# +# u2#)

instance Addition# Vector3D# Vector3I# Vector3I# where
  {-# INLINE (+#) #-}
  Vector3D## r1# f1# u1# +# Vector3I## r2# f2# u2# =
    Vector3I## (r1# +# r2#) (f1# +# f2#) (u1# +# u2#)

instance Addition# Vector3I# Vector3D# Vector3I# where
  {-# INLINE (+#) #-}
  Vector3I## r1# f1# u1# +# Vector3D## r2# f2# u2# =
    Vector3I## (r1# +# r2#) (f1# +# f2#) (u1# +# u2#)

instance Addition# Vector3I# Vector3I# Vector3I# where
  {-# INLINE (+#) #-}
  Vector3I## r1# f1# u1# +# Vector3I## r2# f2# u2# =
    Vector3I## (r1# +# r2#) (f1# +# f2#) (u1# +# u2#)

instance Addition# Vector4D# Vector4D# Vector4D# where
  {-# INLINE (+#) #-}
  Vector4D## a1# b1# c1# d1# +# Vector4D## a2# b2# c2# d2# =
    Vector4D## (a1# +# a2#) (b1# +# b2#) (c1# +# c2#) (d1# +# d2#)

----- SUBTRACTION -----

class
  Subtraction# (lhs :: TYPE lhsRep) (rhs :: TYPE rhsRep) (result :: TYPE resultRep)
    | lhs rhs -> result
  where
  (-#) :: lhs -> rhs -> result

infixl 6 -#

instance Subtraction# Double# Double# Double# where
  {-# INLINE (-#) #-}
  (-#) = (GHC.Exts.-##)

instance Subtraction# Double# Interval# Interval# where
  {-# INLINE (-#) #-}
  value# -# Interval## low# high# = Interval## (value# -# high#) (value# -# low#)

instance Subtraction# Interval# Double# Interval# where
  {-# INLINE (-#) #-}
  Interval## low# high# -# value# = Interval## (low# -# value#) (high# -# value#)

instance Subtraction# Interval# Interval# Interval# where
  {-# INLINE (-#) #-}
  Interval## low1# high1# -# Interval## low2# high2# =
    Interval## (low1# -# high2#) (high1# -# low2#)

instance Subtraction# Vector2D# Vector2D# Vector2D# where
  {-# INLINE (-#) #-}
  Vector2D## x1# y1# -# Vector2D## x2# y2# = Vector2D## (x1# -# x2#) (y1# -# y2#)

instance Subtraction# Vector2D# Vector2I# Vector2I# where
  {-# INLINE (-#) #-}
  Vector2D## x1# y1# -# Vector2I## x2# y2# = Vector2I## (x1# -# x2#) (y1# -# y2#)

instance Subtraction# Vector2I# Vector2D# Vector2I# where
  {-# INLINE (-#) #-}
  Vector2I## x1# y1# -# Vector2D## x2# y2# = Vector2I## (x1# -# x2#) (y1# -# y2#)

instance Subtraction# Vector2I# Vector2I# Vector2I# where
  {-# INLINE (-#) #-}
  Vector2I## x1# y1# -# Vector2I## x2# y2# = Vector2I## (x1# -# x2#) (y1# -# y2#)

instance Subtraction# Vector3D# Vector3D# Vector3D# where
  {-# INLINE (-#) #-}
  Vector3D## r1# f1# u1# -# Vector3D## r2# f2# u2# =
    Vector3D## (r1# -# r2#) (f1# -# f2#) (u1# -# u2#)

instance Subtraction# Vector3D# Vector3I# Vector3I# where
  {-# INLINE (-#) #-}
  Vector3D## r1# f1# u1# -# Vector3I## r2# f2# u2# =
    Vector3I## (r1# -# r2#) (f1# -# f2#) (u1# -# u2#)

instance Subtraction# Vector3I# Vector3D# Vector3I# where
  {-# INLINE (-#) #-}
  Vector3I## r1# f1# u1# -# Vector3D## r2# f2# u2# =
    Vector3I## (r1# -# r2#) (f1# -# f2#) (u1# -# u2#)

instance Subtraction# Vector3I# Vector3I# Vector3I# where
  {-# INLINE (-#) #-}
  Vector3I## r1# f1# u1# -# Vector3I## r2# f2# u2# =
    Vector3I## (r1# -# r2#) (f1# -# f2#) (u1# -# u2#)

instance Subtraction# Vector4D# Vector4D# Vector4D# where
  {-# INLINE (-#) #-}
  Vector4D## a1# b1# c1# d1# -# Vector4D## a2# b2# c2# d2# =
    Vector4D## (a1# -# a2#) (b1# -# b2#) (c1# -# c2#) (d1# -# d2#)

----- MULTIPLICATION -----

class
  Multiplication# (lhs :: TYPE lhsRep) (rhs :: TYPE rhsRep) (result :: TYPE resultRep)
    | lhs rhs -> result
  where
  (*#) :: lhs -> rhs -> result

infixl 7 *#

instance Multiplication# Double# Double# Double# where
  {-# INLINE (*#) #-}
  (*#) = (GHC.Exts.*##)

instance Multiplication# Double# Interval# Interval# where
  {-# INLINE (*#) #-}
  value# *# Interval## low# high# = Interval## (value# *# low#) (value# *# high#)

instance Multiplication# Interval# Double# Interval# where
  {-# INLINE (*#) #-}
  Interval## low# high# *# value# = Interval## (low# *# value#) (high# *# value#)

instance Multiplication# Interval# Interval# Interval# where
  {-# INLINE (*#) #-}
  Interval## low1# high1# *# Interval## low2# high2# =
    hull4# (low1# *# low2#) (low1# *# high2#) (high1# *# low2#) (high1# *# high2#)

instance Multiplication# Double# Vector2D# Vector2D# where
  {-# INLINE (*#) #-}
  value# *# Vector2D## x# y# = Vector2D## (value# *# x#) (value# *# y#)

instance Multiplication# Vector2D# Double# Vector2D# where
  {-# INLINE (*#) #-}
  Vector2D## x# y# *# value# = Vector2D## (x# *# value#) (y# *# value#)

instance Multiplication# Interval# Vector2D# Vector2I# where
  {-# INLINE (*#) #-}
  interval# *# Vector2D## x# y# = Vector2I## (interval# *# x#) (interval# *# y#)

instance Multiplication# Vector2D# Interval# Vector2I# where
  {-# INLINE (*#) #-}
  Vector2D## x# y# *# interval# = Vector2I## (x# *# interval#) (y# *# interval#)

instance Multiplication# Double# Vector2I# Vector2I# where
  {-# INLINE (*#) #-}
  value# *# Vector2I## x# y# = Vector2I## (value# *# x#) (value# *# y#)

instance Multiplication# Vector2I# Double# Vector2I# where
  {-# INLINE (*#) #-}
  Vector2I## x# y# *# value# = Vector2I## (x# *# value#) (y# *# value#)

instance Multiplication# Interval# Vector2I# Vector2I# where
  {-# INLINE (*#) #-}
  interval# *# Vector2I## x# y# = Vector2I## (interval# *# x#) (interval# *# y#)

instance Multiplication# Vector2I# Interval# Vector2I# where
  {-# INLINE (*#) #-}
  Vector2I## x# y# *# interval# = Vector2I## (x# *# interval#) (y# *# interval#)

instance Multiplication# Double# Vector3D# Vector3D# where
  {-# INLINE (*#) #-}
  value# *# Vector3D## r# f# u# =
    Vector3D## (value# *# r#) (value# *# f#) (value# *# u#)

instance Multiplication# Vector3D# Double# Vector3D# where
  {-# INLINE (*#) #-}
  Vector3D## r# f# u# *# value# =
    Vector3D## (r# *# value#) (f# *# value#) (u# *# value#)

instance Multiplication# Interval# Vector3D# Vector3I# where
  {-# INLINE (*#) #-}
  interval# *# Vector3D## r# f# u# =
    Vector3I## (interval# *# r#) (interval# *# f#) (interval# *# u#)

instance Multiplication# Vector3D# Interval# Vector3I# where
  {-# INLINE (*#) #-}
  Vector3D## r# f# u# *# interval# =
    Vector3I## (r# *# interval#) (f# *# interval#) (u# *# interval#)

instance Multiplication# Double# Vector3I# Vector3I# where
  {-# INLINE (*#) #-}
  value# *# Vector3I## r# f# u# =
    Vector3I## (value# *# r#) (value# *# f#) (value# *# u#)

instance Multiplication# Vector3I# Double# Vector3I# where
  {-# INLINE (*#) #-}
  Vector3I## r# f# u# *# value# =
    Vector3I## (r# *# value#) (f# *# value#) (u# *# value#)

instance Multiplication# Interval# Vector3I# Vector3I# where
  {-# INLINE (*#) #-}
  interval# *# Vector3I## r# f# u# =
    Vector3I## (interval# *# r#) (interval# *# f#) (interval# *# u#)

instance Multiplication# Vector3I# Interval# Vector3I# where
  {-# INLINE (*#) #-}
  Vector3I## r# f# u# *# interval# =
    Vector3I## (r# *# interval#) (f# *# interval#) (u# *# interval#)

instance Multiplication# Double# Matrix2D# Matrix2D# where
  {-# INLINE (*#) #-}
  value#
    *# Matrix2D##
         (# m11#, m12# #)
         (# m21#, m22# #) =
      Matrix2D##
        (# value# *# m11#, value# *# m12# #)
        (# value# *# m21#, value# *# m22# #)

instance Multiplication# Matrix2D# Double# Matrix2D# where
  {-# INLINE (*#) #-}
  matrix# *# value# = value# *# matrix#

instance Multiplication# Double# Matrix3D# Matrix3D# where
  {-# INLINE (*#) #-}
  value#
    *# Matrix3D##
         (# m11#, m12#, m13# #)
         (# m21#, m22#, m23# #)
         (# m31#, m32#, m33# #) =
      Matrix3D##
        (# value# *# m11#, value# *# m12#, value# *# m13# #)
        (# value# *# m21#, value# *# m22#, value# *# m23# #)
        (# value# *# m31#, value# *# m32#, value# *# m33# #)

instance Multiplication# Matrix3D# Double# Matrix3D# where
  {-# INLINE (*#) #-}
  matrix# *# value# = value# *# matrix#

instance Multiplication# Double# Matrix4D# Matrix4D# where
  {-# INLINE (*#) #-}
  value#
    *# Matrix4D##
         (# m11#, m12#, m13#, m14# #)
         (# m21#, m22#, m23#, m24# #)
         (# m31#, m32#, m33#, m34# #)
         (# m41#, m42#, m43#, m44# #) =
      Matrix4D##
        (# value# *# m11#, value# *# m12#, value# *# m13#, value# *# m14# #)
        (# value# *# m21#, value# *# m22#, value# *# m23#, value# *# m24# #)
        (# value# *# m31#, value# *# m32#, value# *# m33#, value# *# m34# #)
        (# value# *# m41#, value# *# m42#, value# *# m43#, value# *# m44# #)

instance Multiplication# Matrix4D# Double# Matrix4D# where
  {-# INLINE (*#) #-}
  matrix# *# value# = value# *# matrix#

instance Multiplication# Matrix2D# Vector2D# Vector2D# where
  {-# INLINE (*#) #-}
  Matrix2D##
    (# m11#, m12# #)
    (# m21#, m22# #)
    *# Vector2D## a# b# =
      Vector2D##
        (m11# *# a# +# m12# *# b#)
        (m21# *# a# +# m22# *# b#)

instance Multiplication# Matrix3D# Vector3D# Vector3D# where
  {-# INLINEABLE (*#) #-}
  Matrix3D##
    (# m11#, m12#, m13# #)
    (# m21#, m22#, m23# #)
    (# m31#, m32#, m33# #)
    *# Vector3D## a# b# c# =
      Vector3D##
        (m11# *# a# +# m12# *# b# +# m13# *# c#)
        (m21# *# a# +# m22# *# b# +# m23# *# c#)
        (m31# *# a# +# m32# *# b# +# m33# *# c#)

instance Multiplication# Matrix4D# Vector4D# Vector4D# where
  {-# INLINEABLE (*#) #-}
  Matrix4D##
    (# m11#, m12#, m13#, m14# #)
    (# m21#, m22#, m23#, m24# #)
    (# m31#, m32#, m33#, m34# #)
    (# m41#, m42#, m43#, m44# #)
    *# Vector4D## a# b# c# d# =
      Vector4D##
        (m11# *# a# +# m12# *# b# +# m13# *# c# +# m14# *# d#)
        (m21# *# a# +# m22# *# b# +# m23# *# c# +# m24# *# d#)
        (m31# *# a# +# m32# *# b# +# m33# *# c# +# m34# *# d#)
        (m41# *# a# +# m42# *# b# +# m43# *# c# +# m44# *# d#)

instance Multiplication# Matrix2I# Vector2D# Vector2I# where
  {-# INLINE (*#) #-}
  Matrix2I##
    (# m11#, m12# #)
    (# m21#, m22# #)
    *# Vector2D## a# b# =
      Vector2I##
        (m11# *# a# +# m12# *# b#)
        (m21# *# a# +# m22# *# b#)

instance Multiplication# Matrix3I# Vector3D# Vector3I# where
  {-# INLINEABLE (*#) #-}
  Matrix3I##
    (# m11#, m12#, m13# #)
    (# m21#, m22#, m23# #)
    (# m31#, m32#, m33# #)
    *# Vector3D## a# b# c# =
      Vector3I##
        (m11# *# a# +# m12# *# b# +# m13# *# c#)
        (m21# *# a# +# m22# *# b# +# m23# *# c#)
        (m31# *# a# +# m32# *# b# +# m33# *# c#)

instance Multiplication# Matrix2I# Vector2I# Vector2I# where
  {-# INLINE (*#) #-}
  Matrix2I##
    (# m11#, m12# #)
    (# m21#, m22# #)
    *# Vector2I## a# b# =
      Vector2I##
        (m11# *# a# +# m12# *# b#)
        (m21# *# a# +# m22# *# b#)

instance Multiplication# Matrix3I# Vector3I# Vector3I# where
  {-# INLINEABLE (*#) #-}
  Matrix3I##
    (# m11#, m12#, m13# #)
    (# m21#, m22#, m23# #)
    (# m31#, m32#, m33# #)
    *# Vector3I## a# b# c# =
      Vector3I##
        (m11# *# a# +# m12# *# b# +# m13# *# c#)
        (m21# *# a# +# m22# *# b# +# m23# *# c#)
        (m31# *# a# +# m32# *# b# +# m33# *# c#)

----- DIVISION -----

class
  Division# (lhs :: TYPE lhsRep) (rhs :: TYPE rhsRep) (result :: TYPE resultRep)
    | lhs rhs -> result
  where
  (/#) :: lhs -> rhs -> result

infixl 7 /#

instance Division# Double# Double# Double# where
  {-# INLINE (/#) #-}
  (/#) = (GHC.Exts./##)

instance Division# Double# Interval# Interval# where
  {-# INLINE (/#) #-}
  value# /# Interval## low# high# =
    case (# low# <=# 0.0##, high# >=# 0.0## #) of
      (# True#, True# #) -> Interval## (-1.0## /# 0.0##) (1.0## /# 0.0##)
      (# _, _ #) -> Interval## (value# /# low#) (value# /# high#)

instance Division# Interval# Double# Interval# where
  {-# INLINE (/#) #-}
  Interval## low# high# /# value# =
    case value# ==# 0.0## of
      True# -> Interval## (-1.0## /# 0.0##) (1.0## /# 0.0##)
      False# -> Interval## (low# /# value#) (high# /# value#)

instance Division# Interval# Interval# Interval# where
  {-# INLINE (/#) #-}
  Interval## low1# high1# /# Interval## low2# high2# =
    case (# low2# <=# 0.0##, high2# >=# 0.0## #) of
      (# True#, True# #) -> Interval## (-1.0## /# 0.0##) (1.0## /# 0.0##)
      (# _, _ #) -> hull4# (low1# /# low2#) (low1# /# high2#) (high1# /# low2#) (high1# /# high2#)

instance Division# Vector2D# Double# Vector2D# where
  {-# INLINE (/#) #-}
  Vector2D## x# y# /# value# = Vector2D## (x# /# value#) (y# /# value#)

instance Division# Vector3D# Double# Vector3D# where
  {-# INLINE (/#) #-}
  Vector3D## r# f# u# /# value# = Vector3D## (r# /# value#) (f# /# value#) (u# /# value#)

instance Division# Vector2D# Interval# Vector2I# where
  {-# INLINE (/#) #-}
  Vector2D## x# y# /# interval# = Vector2I## (x# /# interval#) (y# /# interval#)

instance Division# Vector3D# Interval# Vector3I# where
  {-# INLINE (/#) #-}
  Vector3D## r# f# u# /# interval# =
    Vector3I## (r# /# interval#) (f# /# interval#) (u# /# interval#)

instance Division# Vector2I# Double# Vector2I# where
  {-# INLINE (/#) #-}
  Vector2I## x# y# /# value# = Vector2I## (x# /# value#) (y# /# value#)

instance Division# Vector3I# Double# Vector3I# where
  {-# INLINE (/#) #-}
  Vector3I## r# f# u# /# value# = Vector3I## (r# /# value#) (f# /# value#) (u# /# value#)

instance Division# Vector2I# Interval# Vector2I# where
  {-# INLINE (/#) #-}
  Vector2I## x# y# /# interval# = Vector2I## (x# /# interval#) (y# /# interval#)

instance Division# Vector3I# Interval# Vector3I# where
  {-# INLINE (/#) #-}
  Vector3I## r# f# u# /# interval# =
    Vector3I## (r# /# interval#) (f# /# interval#) (u# /# interval#)

instance Division# Matrix2D# Double# Matrix2D# where
  {-# INLINE (/#) #-}
  matrix# /# value# = (1.0## /# value#) *# matrix#

instance Division# Matrix3D# Double# Matrix3D# where
  {-# INLINE (/#) #-}
  matrix# /# value# = (1.0## /# value#) *# matrix#

instance Division# Matrix4D# Double# Matrix4D# where
  {-# INLINE (/#) #-}
  matrix# /# value# = (1.0## /# value#) *# matrix#

instance Division# Matrix2I# Interval# Matrix2I# where
  Matrix2I##
    (# m11#, m12# #)
    (# m21#, m22# #)
    /# interval# =
      Matrix2I##
        (# m11# /# interval#, m12# /# interval# #)
        (# m21# /# interval#, m22# /# interval# #)

instance Division# Matrix3I# Interval# Matrix3I# where
  Matrix3I##
    (# m11#, m12#, m13# #)
    (# m21#, m22#, m23# #)
    (# m31#, m32#, m33# #)
    /# interval# =
      Matrix3I##
        (# m11# /# interval#, m12# /# interval#, m13# /# interval# #)
        (# m21# /# interval#, m22# /# interval#, m23# /# interval# #)
        (# m31# /# interval#, m32# /# interval#, m33# /# interval# #)

----- DOT MULTIPLICATION -----

class
  DotMultiplication# (lhs :: TYPE lhsRep) (rhs :: TYPE rhsRep) (result :: TYPE resultRep)
    | lhs rhs -> result
  where
  dot# :: lhs -> rhs -> result

instance DotMultiplication# Vector2D# Vector2D# Double# where
  {-# INLINE dot# #-}
  Vector2D## x1# y1# `dot#` Vector2D## x2# y2# =
    x1# *# x2# +# y1# *# y2#

instance DotMultiplication# Vector2D# Vector2I# Interval# where
  {-# INLINE dot# #-}
  Vector2D## x1# y1# `dot#` Vector2I## x2# y2# =
    x1# *# x2# +# y1# *# y2#

instance DotMultiplication# Vector2I# Vector2D# Interval# where
  {-# INLINE dot# #-}
  Vector2I## x1# y1# `dot#` Vector2D## x2# y2# =
    x1# *# x2# +# y1# *# y2#

instance DotMultiplication# Vector2I# Vector2I# Interval# where
  {-# INLINE dot# #-}
  Vector2I## x1# y1# `dot#` Vector2I## x2# y2# =
    x1# *# x2# +# y1# *# y2#

instance DotMultiplication# Vector3D# Vector3D# Double# where
  {-# INLINE dot# #-}
  Vector3D## r1# f1# u1# `dot#` Vector3D## r2# f2# u2# =
    r1# *# r2# +# f1# *# f2# +# u1# *# u2#

instance DotMultiplication# Vector3D# Vector3I# Interval# where
  {-# INLINE dot# #-}
  Vector3D## r1# f1# u1# `dot#` Vector3I## r2# f2# u2# =
    r1# *# r2# +# f1# *# f2# +# u1# *# u2#

instance DotMultiplication# Vector3I# Vector3D# Interval# where
  {-# INLINE dot# #-}
  Vector3I## r1# f1# u1# `dot#` Vector3D## r2# f2# u2# =
    r1# *# r2# +# f1# *# f2# +# u1# *# u2#

instance DotMultiplication# Vector3I# Vector3I# Interval# where
  {-# INLINE dot# #-}
  Vector3I## r1# f1# u1# `dot#` Vector3I## r2# f2# u2# =
    r1# *# r2# +# f1# *# f2# +# u1# *# u2#

instance DotMultiplication# Vector4D# Vector4D# Double# where
  {-# INLINE dot# #-}
  Vector4D## a1# b1# c1# d1# `dot#` Vector4D## a2# b2# c2# d2# =
    a1# *# a2# +# b1# *# b2# +# c1# *# c2# +# d1# *# d2#

----- COMPARISON -----

class Eq# (a :: TYPE rep) where
  (==#) :: a -> a -> Bool#

instance Eq# Double# where
  {-# INLINE (==#) #-}
  first# ==# second# = Bool# (first# GHC.Exts.==## second#)

infix 4 ==#

{-# INLINE (>#) #-}
(>#) :: Double# -> Double# -> Bool#
first# ># second# = Bool# (first# GHC.Exts.>## second#)

infix 4 >#

{-# INLINE (<#) #-}
(<#) :: Double# -> Double# -> Bool#
first# <# second# = Bool# (first# GHC.Exts.<## second#)

infix 4 <#

{-# INLINE (>=#) #-}
(>=#) :: Double# -> Double# -> Bool#
first# >=# second# = Bool# (first# GHC.Exts.>=## second#)

infix 4 >=#

{-# INLINE (<=#) #-}
(<=#) :: Double# -> Double# -> Bool#
first# <=# second# = Bool# (first# GHC.Exts.<=## second#)

infix 4 <=#

{-# INLINE equalWithin# #-}
equalWithin# :: Double# -> Double# -> Double# -> Bool#
equalWithin# tolerance# x# y# = abs# (x# -# y#) <=# tolerance#

----- BOOLEAN OPERATIONS -----

{-# INLINE (&&#) #-}
(&&#) :: Bool# -> Bool# -> Bool#
Bool# first# &&# Bool# second# = Bool# (GHC.Exts.andI# first# second#)

infixr 3 &&#

{-# INLINE (||#) #-}
(||#) :: Bool# -> Bool# -> Bool#
Bool# first# ||# Bool# second# = Bool# (GHC.Exts.orI# first# second#)

infixr 2 ||#

----- CLAMP TO -----

class ClampTo# (b :: TYPE bRep) (a :: TYPE aRep) where
  clampTo# :: b -> a -> a

instance ClampTo# Interval# Double# where
  {-# INLINE clampTo# #-}
  clampTo# (Interval## low# high#) value# =
    case value# <# low# of
      True# -> low#
      False# -> case value# ># high# of
        True# -> high#
        False# -> value#

instance ClampTo# Vector2I# Vector2D# where
  {-# INLINE clampTo# #-}
  clampTo# (Vector2I## xInterval# yInterval#) (Vector2D## xValue# yValue#) =
    Vector2D## (clampTo# xInterval# xValue#) (clampTo# yInterval# yValue#)

instance ClampTo# Vector3I# Vector3D# where
  {-# INLINE clampTo# #-}
  clampTo# (Vector3I## rInterval# gInterval# bInterval#) (Vector3D## rValue# gValue# bValue#) =
    Vector3D##
      (clampTo# rInterval# rValue#)
      (clampTo# gInterval# gValue#)
      (clampTo# bInterval# bValue#)

----- MIDPOINT -----

class Midpoint# (a :: TYPE aRep) (b :: TYPE bRep) | a -> b where
  midpoint# :: a -> b

instance Midpoint# Interval# Double# where
  {-# INLINE midpoint# #-}
  midpoint# (Interval## low# high#) = 0.5## *# (low# +# high#)

instance Midpoint# Vector2I# Vector2D# where
  {-# INLINE midpoint# #-}
  midpoint# (Vector2I## x# y#) = Vector2D## (midpoint# x#) (midpoint# y#)

instance Midpoint# Vector3I# Vector3D# where
  {-# INLINE midpoint# #-}
  midpoint# (Vector3I## r# g# b#) =
    Vector3D## (midpoint# r#) (midpoint# g#) (midpoint# b#)

----- DIAMETER -----

class Diameter# (a :: TYPE rep) where
  diameter# :: a -> Double#

instance Diameter# Interval# where
  {-# INLINE diameter# #-}
  diameter# (Interval## low# high#) = high# -# low#

instance Diameter# Vector2I# where
  {-# INLINE diameter# #-}
  diameter# (Vector2I## x# y#) = hypot2# (diameter# x#) (diameter# y#)

----- EXCLUSION -----

class Exclusion# (a :: TYPE aRep) (b :: TYPE bRep) | b -> a where
  exclusion# :: a -> b -> Double#

  -- The implementation of inclusion# should always just be the negation of exclusion#,
  -- but it doesn't seem to be possible to write a single default implementation of inclusion#
  -- since it would have to work with multiple different representation types
  inclusion# :: a -> b -> Double#

instance Exclusion# Double# Interval# where
  {-# INLINE exclusion# #-}
  exclusion# value# (Interval## low# high#) = max# (low# -# value#) (value# -# high#)
  {-# INLINE inclusion# #-}
  inclusion# value# interval# = negate# (exclusion# value# interval#)

instance Exclusion# Vector2D# Vector2I# where
  {-# INLINEABLE exclusion# #-}
  exclusion# (Vector2D## vx# vy#) (Vector2I## bx# by#) = do
    let exclusionX# = exclusion# vx# bx#
    let exclusionY# = exclusion# vy# by#
    let positiveX# = exclusionX# ># 0.0##
    let positiveY# = exclusionY# ># 0.0##
    case (# positiveX#, positiveY# #) of
      (# True#, True# #) -> hypot2# exclusionX# exclusionY#
      (# True#, False# #) -> exclusionX#
      (# False#, True# #) -> exclusionY#
      (# False#, False# #) -> max# exclusionX# exclusionY#
  {-# INLINE inclusion# #-}
  inclusion# vector2D# vector2I# = negate# (exclusion# vector2D# vector2I#)

----- SEPARATION -----

class Separation# (a :: TYPE rep) where
  separation# :: a -> a -> Double#

  -- The implementation of overlap# should always just be the negation of separation#,
  -- but it doesn't seem to be possible to write a single default implementation of overlap#
  -- since it would have to work with multiple different representation types
  overlap# :: a -> a -> Double#

instance Separation# Interval# where
  {-# INLINE separation# #-}
  separation# (Interval## low1# high1#) (Interval## low2# high2#) =
    max# (low1# -# high2#) (low2# -# high1#)
  {-# INLINE overlap# #-}
  overlap# first# second# = negate# (separation# first# second#)

instance Separation# Vector2I# where
  {-# INLINEABLE separation# #-}
  separation# (Vector2I## x1# y1#) (Vector2I## x2# y2#) = do
    let separationX# = separation# x1# x2#
    let separationY# = separation# y1# y2#
    let positiveX# = separationX# ># 0.0##
    let positiveY# = separationY# ># 0.0##
    case (# positiveX#, positiveY# #) of
      (# True#, True# #) -> hypot2# separationX# separationY#
      (# True#, False# #) -> separationX#
      (# False#, True# #) -> separationY#
      (# False#, False# #) -> max# separationX# separationY#
  {-# INLINE overlap# #-}
  overlap# first# second# = negate# (separation# first# second#)

----- INTERSECTS -----

class Intersects# (a :: TYPE aRep) (b :: TYPE bRep) where
  intersects# :: Double# -> a -> b -> Bool#

instance Intersects# Double# Interval# where
  {-# INLINE intersects# #-}
  intersects# tolerance# value# interval# =
    exclusion# value# interval# <=# tolerance#

instance Intersects# Interval# Double# where
  {-# INLINE intersects# #-}
  intersects# tolerance# interval# value# =
    intersects# tolerance# value# interval#

instance Intersects# Interval# Interval# where
  {-# INLINE intersects# #-}
  intersects# tolerance# interval1# interval2# =
    separation# interval1# interval2# <=# tolerance#

instance Intersects# Vector2D# Vector2I# where
  {-# INLINE intersects# #-}
  intersects# tolerance# (Vector2D## vx# vy#) (Vector2I## bx# by#) =
    intersects# tolerance# vx# bx# &&# intersects# tolerance# vy# by#

instance Intersects# Vector2I# Vector2D# where
  {-# INLINE intersects# #-}
  intersects# tolerance# vector2I# vector2D# =
    intersects# tolerance# vector2D# vector2I#

instance Intersects# Vector2I# Vector2I# where
  {-# INLINE intersects# #-}
  intersects# tolerance# (Vector2I## x1# y1#) (Vector2I## x2# y2#) =
    intersects# tolerance# x1# x2# &&# intersects# tolerance# y1# y2#

instance Intersects# Vector3D# Vector3I# where
  {-# INLINE intersects# #-}
  intersects# tolerance# (Vector3D## vr# vf# vu#) (Vector3I## br# bf# bu#) =
    intersects# tolerance# vr# br#
      &&# intersects# tolerance# vf# bf#
      &&# intersects# tolerance# vu# bu#

instance Intersects# Vector3I# Vector3D# where
  {-# INLINE intersects# #-}
  intersects# tolerance# vector3I# vector3D# =
    intersects# tolerance# vector3D# vector3I#

instance Intersects# Vector3I# Vector3I# where
  {-# INLINE intersects# #-}
  intersects# tolerance# (Vector3I## r1# f1# u1#) (Vector3I## r2# f2# u2#) =
    intersects# tolerance# r1# r2#
      &&# intersects# tolerance# f1# f2#
      &&# intersects# tolerance# u1# u2#

----- FUNCTIONS -----

{-# INLINE squared# #-}
squared# :: Double# -> Double#
squared# value# = value# *# value#

{-# INLINE sqrt# #-}
sqrt# :: Double# -> Double#
sqrt# = GHC.Exts.sqrtDouble#

{-# INLINE max# #-}
max# :: Double# -> Double# -> Double#
max# a# b# =
  case (# a# >=# b#, b# >=# a# #) of
    (# True#, False# #) -> a#
    (# False#, True# #) -> b#
    -- Values are equal, so can return either
    (# True#, True# #) -> a#
    -- One of a# or b# is NaN, so return NaN
    (# False#, False# #) -> 0.0## /# 0.0##

{-# INLINE min# #-}
min# :: Double# -> Double# -> Double#
min# a# b# =
  case (# a# <=# b#, b# <=# a# #) of
    (# True#, False# #) -> a#
    (# False#, True# #) -> b#
    -- Values are equal, so can return either
    (# True#, True# #) -> a#
    -- One of a# or b# is NaN, so return NaN
    (# False#, False# #) -> 0.0## /# 0.0##

{-# INLINE abs# #-}
abs# :: Double# -> Double#
abs# = GHC.Exts.fabsDouble#

{-# INLINE sin# #-}
sin# :: Double# -> Double#
sin# = GHC.Exts.sinDouble#

{-# INLINE cos# #-}
cos# :: Double# -> Double#
cos# = GHC.Exts.cosDouble#

{-# INLINE tan# #-}
tan# :: Double# -> Double#
tan# = GHC.Exts.tanDouble#

{-# INLINE asin# #-}
asin# :: Double# -> Double#
asin# = GHC.Exts.asinDouble#

{-# INLINE acos# #-}
acos# :: Double# -> Double#
acos# = GHC.Exts.acosDouble#

{-# INLINE atan# #-}
atan# :: Double# -> Double#
atan# = GHC.Exts.atanDouble#

{-# INLINE hypot2# #-}
hypot2# :: Double# -> Double# -> Double#
hypot2# x# y# = sqrt# (x# *# x# +# y# *# y#)

{-# INLINE hypot3# #-}
hypot3# :: Double# -> Double# -> Double# -> Double#
hypot3# x# y# z# = sqrt# (x# *# x# +# y# *# y# +# z# *# z#)

{-# INLINE hull3# #-}
hull3# :: Double# -> Double# -> Double# -> Interval#
hull3# a# b# c# =
  Interval## (a# `min#` b# `min#` c#) (a# `max#` b# `max#` c#)

{-# INLINE hull4# #-}
hull4# :: Double# -> Double# -> Double# -> Double# -> Interval#
hull4# a# b# c# d# =
  Interval## (a# `min#` b# `min#` c# `min#` d#) (a# `max#` b# `max#` c# `max#` d#)

{-# INLINE determinant2D# #-}
determinant2D# :: Matrix2D# -> Double#
determinant2D# matrix# = do
  let Matrix2D##
        (# m11#, m12# #)
        (# m21#, m22# #) = matrix#
  m11# *# m22# -# m12# *# m21#

columns2D# :: Vector2D# -> Vector2D# -> Matrix2D#
columns2D# (Vector2D## m11# m21#) (Vector2D## m12# m22#) =
  Matrix2D##
    (# m11#, m12# #)
    (# m21#, m22# #)

columns3D# :: Vector3D# -> Vector3D# -> Vector3D# -> Matrix3D#
columns3D# (Vector3D## m11# m21# m31#) (Vector3D## m12# m22# m32#) (Vector3D## m13# m23# m33#) =
  Matrix3D##
    (# m11#, m12#, m13# #)
    (# m21#, m22#, m23# #)
    (# m31#, m32#, m33# #)

columns4D# :: Vector4D# -> Vector4D# -> Vector4D# -> Vector4D# -> Matrix4D#
columns4D#
  (Vector4D## m11# m21# m31# m41#)
  (Vector4D## m12# m22# m32# m42#)
  (Vector4D## m13# m23# m33# m43#)
  (Vector4D## m14# m24# m34# m44#) =
    Matrix4D##
      (# m11#, m12#, m13#, m14# #)
      (# m21#, m22#, m23#, m24# #)
      (# m31#, m32#, m33#, m34# #)
      (# m41#, m42#, m43#, m44# #)

columns2I# :: Vector2I# -> Vector2I# -> Matrix2I#
columns2I# (Vector2I## m11# m21#) (Vector2I## m12# m22#) =
  Matrix2I##
    (# m11#, m12# #)
    (# m21#, m22# #)

columns3I# :: Vector3I# -> Vector3I# -> Vector3I# -> Matrix3I#
columns3I# (Vector3I## m11# m21# m31#) (Vector3I## m12# m22# m32#) (Vector3I## m13# m23# m33#) =
  Matrix3I##
    (# m11#, m12#, m13# #)
    (# m21#, m22#, m23# #)
    (# m31#, m32#, m33# #)

{-# INLINE determinant2I# #-}
determinant2I# :: Matrix2I# -> Interval#
determinant2I# matrix# = do
  let Matrix2I##
        (# m11#, m12# #)
        (# m21#, m22# #) = matrix#
  m11# *# m22# -# m12# *# m21#

{-# INLINE determinant3D# #-}
determinant3D# :: Matrix3D# -> Double#
determinant3D# matrix# = do
  let Matrix3D##
        (# m11#, m12#, m13# #)
        (# m21#, m22#, m23# #)
        (# m31#, m32#, m33# #) = matrix#
  let cofactor11# =
        determinant2D# $
          Matrix2D##
            (# m22#, m23# #)
            (# m32#, m33# #)
  let cofactor21# =
        negate# $
          determinant2D# $
            Matrix2D##
              (# m12#, m13# #)
              (# m32#, m33# #)
  let cofactor31# =
        determinant2D# $
          Matrix2D##
            (# m12#, m13# #)
            (# m22#, m23# #)
  m11# *# cofactor11# +# m21# *# cofactor21# +# m31# *# cofactor31#

{-# INLINEABLE determinant3I# #-}
determinant3I# :: Matrix3I# -> Interval#
determinant3I# matrix# = do
  let Matrix3I##
        (# m11#, m12#, m13# #)
        (# m21#, m22#, m23# #)
        (# m31#, m32#, m33# #) = matrix#
  let cofactor11# =
        determinant2I# $
          Matrix2I##
            (# m22#, m23# #)
            (# m32#, m33# #)
  let cofactor21# =
        negate# $
          determinant2I# $
            Matrix2I##
              (# m12#, m13# #)
              (# m32#, m33# #)
  let cofactor31# =
        determinant2I# $
          Matrix2I##
            (# m12#, m13# #)
            (# m22#, m23# #)
  m11# *# cofactor11# +# m21# *# cofactor21# +# m31# *# cofactor31#

{-# INLINE inverse2D# #-}
inverse2D# :: Matrix2D# -> Matrix2D#
inverse2D# matrix# = do
  let Matrix2D##
        (# m11#, m12# #)
        (# m21#, m22# #) = matrix#
  Matrix2D##
    (# m22#, negate# m12# #)
    (# negate# m21#, m11# #)
    /# determinant2D# matrix#

{-# INLINEABLE inverse3D# #-}
inverse3D# :: Matrix3D# -> Matrix3D#
inverse3D# matrix# = do
  let Matrix3D##
        (# m11#, m12#, m13# #)
        (# m21#, m22#, m23# #)
        (# m31#, m32#, m33# #) = matrix#
  let cofactor11# =
        determinant2D# $
          Matrix2D##
            (# m22#, m23# #)
            (# m32#, m33# #)
  let cofactor12# =
        negate# $
          determinant2D# $
            Matrix2D##
              (# m21#, m23# #)
              (# m31#, m33# #)
  let cofactor13# =
        determinant2D# $
          Matrix2D##
            (# m21#, m22# #)
            (# m31#, m32# #)
  let cofactor21# =
        negate# $
          determinant2D# $
            Matrix2D##
              (# m12#, m13# #)
              (# m32#, m33# #)
  let cofactor22# =
        determinant2D# $
          Matrix2D##
            (# m11#, m13# #)
            (# m31#, m33# #)
  let cofactor23# =
        negate# $
          determinant2D# $
            Matrix2D##
              (# m11#, m12# #)
              (# m31#, m32# #)
  let cofactor31# =
        determinant2D# $
          Matrix2D##
            (# m12#, m13# #)
            (# m22#, m23# #)
  let cofactor32# =
        negate# $
          determinant2D# $
            Matrix2D##
              (# m11#, m13# #)
              (# m21#, m23# #)
  let cofactor33# =
        determinant2D# $
          Matrix2D##
            (# m11#, m12# #)
            (# m21#, m22# #)
  -- Expansion along first column
  let determinant# = m11# *# cofactor11# +# m21# *# cofactor21# +# m31# *# cofactor31#
  -- Inverse is transpose of cofactor matrix divided by determinant
  Matrix3D##
    (# cofactor11#, cofactor21#, cofactor31# #)
    (# cofactor12#, cofactor22#, cofactor32# #)
    (# cofactor13#, cofactor23#, cofactor33# #)
    /# determinant#

{-# INLINEABLE inverse4D# #-}
inverse4D# :: Matrix4D# -> Matrix4D#
inverse4D# matrix# = do
  let Matrix4D##
        (# m11#, m12#, m13#, m14# #)
        (# m21#, m22#, m23#, m24# #)
        (# m31#, m32#, m33#, m34# #)
        (# m41#, m42#, m43#, m44# #) = matrix#
  -- Shared 2x2 minors from rows 1 and 2 (upperRC#) and rows 3 and 4 (lowerRC#)
  let minor2D# row1# row2# = determinant2D# (Matrix2D## row1# row2#)
  let upper12# =
        minor2D#
          (# m11#, m12# #)
          (# m21#, m22# #)
  let upper13# =
        minor2D#
          (# m11#, m13# #)
          (# m21#, m23# #)
  let upper14# =
        minor2D#
          (# m11#, m14# #)
          (# m21#, m24# #)
  let upper23# =
        minor2D#
          (# m12#, m13# #)
          (# m22#, m23# #)
  let upper24# =
        minor2D#
          (# m12#, m14# #)
          (# m22#, m24# #)
  let upper34# =
        minor2D#
          (# m13#, m14# #)
          (# m23#, m24# #)
  let lower12# =
        minor2D#
          (# m31#, m32# #)
          (# m41#, m42# #)
  let lower13# =
        minor2D#
          (# m31#, m33# #)
          (# m41#, m43# #)
  let lower14# =
        minor2D#
          (# m31#, m34# #)
          (# m41#, m44# #)
  let lower23# =
        minor2D#
          (# m32#, m33# #)
          (# m42#, m43# #)
  let lower24# =
        minor2D#
          (# m32#, m34# #)
          (# m42#, m44# #)
  let lower34# =
        minor2D#
          (# m33#, m34# #)
          (# m43#, m44# #)
  -- Cofactors for rows 1 and 2 are computed by expanding the corresponding
  -- 3x3 minor along its remaining top-row (row 1 or 2) entries using lowerRC#,
  -- and cofactors for rows 3 and 4 similarly using upperRC#
  let cofactor11# = m22# *# lower34# -# m23# *# lower24# +# m24# *# lower23#
  let cofactor12# = m23# *# lower14# -# m21# *# lower34# -# m24# *# lower13#
  let cofactor13# = m21# *# lower24# -# m22# *# lower14# +# m24# *# lower12#
  let cofactor14# = m22# *# lower13# -# m21# *# lower23# -# m23# *# lower12#
  let cofactor21# = m13# *# lower24# -# m12# *# lower34# -# m14# *# lower23#
  let cofactor22# = m11# *# lower34# -# m13# *# lower14# +# m14# *# lower13#
  let cofactor23# = m12# *# lower14# -# m11# *# lower24# -# m14# *# lower12#
  let cofactor24# = m11# *# lower23# -# m12# *# lower13# +# m13# *# lower12#
  let cofactor31# = m42# *# upper34# -# m43# *# upper24# +# m44# *# upper23#
  let cofactor32# = m43# *# upper14# -# m41# *# upper34# -# m44# *# upper13#
  let cofactor33# = m41# *# upper24# -# m42# *# upper14# +# m44# *# upper12#
  let cofactor34# = m42# *# upper13# -# m41# *# upper23# -# m43# *# upper12#
  let cofactor41# = m33# *# upper24# -# m32# *# upper34# -# m34# *# upper23#
  let cofactor42# = m31# *# upper34# -# m33# *# upper14# +# m34# *# upper13#
  let cofactor43# = m32# *# upper14# -# m31# *# upper24# -# m34# *# upper12#
  let cofactor44# = m31# *# upper23# -# m32# *# upper13# +# m33# *# upper12#
  -- Expansion along first column
  let determinant# =
        m11# *# cofactor11# +# m21# *# cofactor21# +# m31# *# cofactor31# +# m41# *# cofactor41#
  -- Inverse is transpose of cofactor matrix divided by determinant
  Matrix4D##
    (# cofactor11#, cofactor21#, cofactor31#, cofactor41# #)
    (# cofactor12#, cofactor22#, cofactor32#, cofactor42# #)
    (# cofactor13#, cofactor23#, cofactor33#, cofactor43# #)
    (# cofactor14#, cofactor24#, cofactor34#, cofactor44# #)
    /# determinant#

{-# INLINE inverse2I# #-}
inverse2I# :: Matrix2I# -> Matrix2I#
inverse2I# matrix# = do
  let Matrix2I##
        (# m11#, m12# #)
        (# m21#, m22# #) = matrix#
  Matrix2I##
    (# m22#, negate# m12# #)
    (# negate# m21#, m11# #)
    /# determinant2I# matrix#

inverse3I# :: Matrix3I# -> Matrix3I#
inverse3I# matrix# = do
  let Matrix3I##
        (# m11#, m12#, m13# #)
        (# m21#, m22#, m23# #)
        (# m31#, m32#, m33# #) = matrix#
  let cofactor11# =
        determinant2I# $
          Matrix2I##
            (# m22#, m23# #)
            (# m32#, m33# #)
  let cofactor12# =
        negate# $
          determinant2I# $
            Matrix2I##
              (# m21#, m23# #)
              (# m31#, m33# #)
  let cofactor13# =
        determinant2I# $
          Matrix2I##
            (# m21#, m22# #)
            (# m31#, m32# #)
  let cofactor21# =
        negate# $
          determinant2I# $
            Matrix2I##
              (# m12#, m13# #)
              (# m32#, m33# #)
  let cofactor22# =
        determinant2I# $
          Matrix2I##
            (# m11#, m13# #)
            (# m31#, m33# #)
  let cofactor23# =
        negate# $
          determinant2I# $
            Matrix2I##
              (# m11#, m12# #)
              (# m31#, m32# #)
  let cofactor31# =
        determinant2I# $
          Matrix2I##
            (# m12#, m13# #)
            (# m22#, m23# #)
  let cofactor32# =
        negate# $
          determinant2I# $
            Matrix2I##
              (# m11#, m13# #)
              (# m21#, m23# #)
  let cofactor33# =
        determinant2I# $
          Matrix2I##
            (# m11#, m12# #)
            (# m21#, m22# #)
  -- Expansion along first column
  let determinant# = m11# *# cofactor11# +# m21# *# cofactor21# +# m31# *# cofactor31#
  -- Inverse is transpose of cofactor matrix divided by determinant
  Matrix3I##
    (# cofactor11#, cofactor21#, cofactor31# #)
    (# cofactor12#, cofactor22#, cofactor32# #)
    (# cofactor13#, cofactor23#, cofactor33# #)
    /# determinant#

{-# INLINE interpolateFrom# #-}
interpolateFrom# :: Double# -> Double# -> Double# -> Double#
interpolateFrom# start# end# t# = start# +# t# *# (end# -# start#)

{-# INLINEABLE quadraticBezier# #-}
quadraticBezier# :: Double# -> Double# -> Double# -> Double# -> Double#
quadraticBezier# p1# p2# p3# t# = do
  let q1# = interpolateFrom# p1# p2# t#
  let q2# = interpolateFrom# p2# p3# t#
  interpolateFrom# q1# q2# t#

{-# INLINEABLE cubicBezier# #-}
cubicBezier# :: Double# -> Double# -> Double# -> Double# -> Double# -> Double#
cubicBezier# p1# p2# p3# p4# t# = do
  let q1# = interpolateFrom# p1# p2# t#
  let q2# = interpolateFrom# p2# p3# t#
  let q3# = interpolateFrom# p3# p4# t#
  quadraticBezier# q1# q2# q3# t#

{-# INLINEABLE quarticBezier# #-}
quarticBezier# :: Double# -> Double# -> Double# -> Double# -> Double# -> Double# -> Double#
quarticBezier# p1# p2# p3# p4# p5# t# = do
  let q1# = interpolateFrom# p1# p2# t#
  let q2# = interpolateFrom# p2# p3# t#
  let q3# = interpolateFrom# p3# p4# t#
  let q4# = interpolateFrom# p4# p5# t#
  cubicBezier# q1# q2# q3# q4# t#

{-# INLINEABLE quinticBezier# #-}
quinticBezier# ::
  Double# ->
  Double# ->
  Double# ->
  Double# ->
  Double# ->
  Double# ->
  Double# ->
  Double#
quinticBezier# p1# p2# p3# p4# p5# p6# t# = do
  let q1# = interpolateFrom# p1# p2# t#
  let q2# = interpolateFrom# p2# p3# t#
  let q3# = interpolateFrom# p3# p4# t#
  let q4# = interpolateFrom# p4# p5# t#
  let q5# = interpolateFrom# p5# p6# t#
  quarticBezier# q1# q2# q3# q4# q5# t#
