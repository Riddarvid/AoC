{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE TypeSynonymInstances #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE TypeOperators #-}
module Days.Day7.Algebra (
  AdditiveGroup(agAdd, agNegate, agZero),
  Module(mScale),
  Unital(uOne)
) where
import AoCUtils.Geometry (Point2, Point (moveBy, scaleBy, origo))

class AdditiveGroup v where
  agAdd :: v -> v -> v
  default agAdd :: Num v => v -> v -> v
  agAdd = (+)

  agNegate :: v -> v
  default agNegate :: Num v => v -> v
  agNegate = negate

  agZero :: v
  default agZero :: Num v => v
  agZero = 0

-- Class for representing a Module https://en.wikipedia.org/wiki/Module_(mathematics)
-- Basically expressing that vectors can be added together and scaled.
class AdditiveGroup v => Module s v where
  mScale :: s -> v -> v
  default mScale :: (s ~ v, Num v) => s -> v -> v
  mScale = (*)

class Unital r where
  uOne :: r
  default uOne :: Num r => r
  uOne = 1

------------------------------------

instance AdditiveGroup Int
instance AdditiveGroup Rational

instance Module Int Int
instance Module Rational Rational

instance Unital Int
instance Unital Rational

instance (Num a) => AdditiveGroup (Point2 a) where
  agAdd :: Point2 a -> Point2 a -> Point2 a
  agAdd = moveBy

  agNegate :: Point2 a -> Point2 a
  agNegate = (`scaleBy` (-1))

  agZero :: Point2 a
  agZero = origo

instance Num s => Module s (Point2 s) where
  mScale :: s -> Point2 s -> Point2 s
  mScale = flip scaleBy