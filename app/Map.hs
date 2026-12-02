module Map where

import Data.Bifoldable (Bifoldable)
import Data.Map.Merge.Strict
import Data.Map.Strict qualified as M

-- Wrapper around the default Map with a better Semigroup instance. The default
-- is equivalent to `Map k (Fist v)`
newtype Map k v = Map (M.Map k v)
  deriving (Functor, Show, Foldable, Bifoldable)

instance (Ord k, Semigroup v) => Semigroup (Map k v) where
  Map lhs <> Map rhs = Map $ merge preserveMissing' preserveMissing' (zipWithMatched \_ l r -> l <> r) lhs rhs

instance (Ord k, Semigroup v) => Monoid (Map k v) where
  mempty = Map mempty

mapOf :: k -> v -> Map k v
mapOf k v = Map $ M.singleton k v

valOf :: (Ord k) => Map k v -> k -> Maybe v
valOf (Map m) k = M.lookup k m

update :: (Ord k) => (v -> v) -> k -> Map k v -> Map k v
update f k (Map m) = Map $ M.update (Just . f) k m

foldMapWithKey :: (Monoid a) => (k -> v -> a) -> Map k v -> a
foldMapWithKey f (Map m) = M.foldrWithKey (\k v a -> f k v <> a) mempty m
