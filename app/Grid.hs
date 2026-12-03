module Grid where

import Control.Monad
import Control.Monad.ST (runST)
import Data.Foldable
import Data.Functor.Identity
import Data.Kind
import Data.Maybe
import Data.Vector hiding (zip)
import Data.Vector.Mutable qualified as M

-- Utilities for dealing with grids and arrays.

stencil :: (Window w arr) => (w a -> b) -> a -> arr a -> arr b
stencil f def arr = over (\i -> f $ sliceOf i def arr) arr

class Indexable array where
  type Index array :: Type
  getAt :: array a -> Index array -> Maybe a
  over :: (Index array -> b) -> array a -> array b

instance Indexable Vector where
  type Index Vector = Int
  getAt v i = v !? i
  over f = imap (\i _ -> f i)

data Grid a = Grid {width :: Int, height :: Int, vec :: Vector a}
  deriving (Functor, Foldable)

gridOf :: [[a]] -> Grid a
gridOf [] = Grid 0 0 mempty
gridOf as@(row : _) = Grid{..}
 where
  width = Prelude.length row
  height = Prelude.length as
  vec = runST do
    builder <- M.new $ width * height
    traverse_ (\(i, a) -> M.write builder i a) $ zip [0 ..] $ join as
    freeze builder

instance Indexable Grid where
  type Index Grid = (Int, Int)
  getAt (Grid{..}) (x, y)
    | x < 0 || y < 0 || x >= width || y >= height = Nothing
    | otherwise = vec !? (x + y * width)
  over f g@Grid{..} = g{vec = imap (\i _ -> f (i `mod` width, i `div` width)) vec}

class (Indexable array) => Window (f :: Type -> Type) (array :: Type -> Type) where
  sliceOf :: Index array -> a -> array a -> f a

instance (Indexable array) => Window Identity array where
  sliceOf i def arr = Identity $ fromMaybe def $ arr `getAt` i

data Around a = Around {before :: a, this :: a, after :: a}
  deriving (Functor)

instance Window Around Vector where
  sliceOf i def v = Around{before = get (-1), this = get 0, after = get 1}
   where
    get offset = fromMaybe def $ v `getAt` (i + offset)

data N = Z | S N

class ToInt (n :: N) where
  toInt :: Int

instance ToInt Z where
  toInt = 0

instance (ToInt n) => ToInt (S n) where
  toInt = toInt @n + 1

data IVec (size :: N) a where
  Cons :: a -> IVec n a -> IVec (S n) a
  Nil :: IVec Z a

instance (IVecOffset n n) => Window (IVec n) Vector where
  sliceOf i def v = fillOffset @n @n get
   where
    get offset = fromMaybe def $ v `getAt` (i + offset)

class IVecOffset (n :: N) (size :: N) where
  fillOffset :: (Int -> a) -> IVec n a

instance IVecOffset Z size where
  fillOffset _ = Nil

instance (ToInt size, ToInt n, IVecOffset n size) => IVecOffset (S n) size where
  fillOffset get = get (size `div` 2 - n) `Cons` fillOffset @n @size get
   where
    n = toInt @n
    size = toInt @size

newtype IVec2 w h a = IVec2 (IVec h (IVec w a))

instance (IVecOffset h h, IVecOffset w w) => Window (IVec2 w h) Grid where
  sliceOf (x, y) def g = IVec2 $ fillOffset @h @h \dy -> fillOffset @w @w \dx -> get dx dy
   where
    get dx dy = fromMaybe def $ g `getAt` (x + dx, y + dy)
