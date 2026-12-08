{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

module Skelly.Core.Utils.HList (
  HList (..),

  -- * HOccurs
  HOccurs,
  hOccurs,

  -- * ++
  (++),
  hAppend,

  -- * HConcat
  HConcat,
  HConcatR,
  hConcat,
) where

import Data.Kind (Type)

data HList xs where
  HNil :: HList '[]
  HCons :: x -> HList xs -> HList (x ': xs)

infixr 5 `HCons`

class HOccurs x xs where
  hOccurs :: HList xs -> x
instance {-# OVERLAPPING #-} HOccurs x (x ': xs) where
  hOccurs (HCons x _) = x
instance (HOccurs x xs) => HOccurs x (y ': xs) where
  hOccurs (HCons _ rest) = hOccurs rest

type family (xs :: [Type]) ++ (ys :: [Type]) :: [Type] where
  '[] ++ ys = ys
  (x ': xs) ++ ys = x ': (xs ++ ys)

hAppend :: HList xs -> HList ys -> HList (xs ++ ys)
hAppend = \cases
  HNil ys -> ys
  (HCons x xs) ys -> HCons x (hAppend xs ys)

type family HConcatR (xss :: [Type]) :: [Type] where
  HConcatR '[] = '[]
  HConcatR (HList xs ': xss) = xs ++ HConcatR xss

class HConcat xss where
  hConcat :: HList xss -> HList (HConcatR xss)
instance HConcat '[] where
  hConcat HNil = HNil
instance (HConcat xss) => HConcat (HList xs ': xss) where
  hConcat (HCons xs xss) = hAppend xs (hConcat xss)
