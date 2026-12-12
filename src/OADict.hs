-- | Неизменяемый словарь с открытой адресацией и линейным пробированием.
module OADict (
  Dict,
  empty,
  size,
  lookup,
  insert,
  delete,
  fromList,
  map,
  filter,
  foldl',
  foldr,
)
where

import Control.Applicative ((<|>))
import Data.Foldable qualified as Foldable
import Data.Hashable (Hashable, hash)
import Data.Maybe (fromMaybe)
import Data.Sequence (Seq)
import Data.Sequence qualified as Seq
import Prelude hiding (filter, foldl', foldr, lookup, map)

data Slot key value = Empty | Deleted | Occupied key value

-- При смене типа ключа может измениться его хеш.
type role Dict nominal representational

-- live — число пар, used — число пар и меток удаления.
data Dict key value = Dict !Int !Int !(Seq (Slot key value))

data Probe value = Found !Int value | Vacant !Int

empty :: Dict key value
empty = emptyWithCapacity 8

emptyWithCapacity :: Int -> Dict key value
emptyWithCapacity capacity = Dict 0 0 (Seq.replicate capacity Empty)

size :: Dict key value -> Int
size (Dict live _ _) = live

-- | Ищем ключ и запоминаем первую ячейку с меткой удаления.
probe :: (Hashable key) => key -> Seq (Slot key value) -> Probe value
probe key slots = go (hash key `mod` capacity) Nothing
 where
  capacity = Seq.length slots
  -- Как минимум половина ячеек пуста, поэтому поиск всегда завершится.
  go index !firstDeleted = case Seq.index slots index of
    Empty -> Vacant (fromMaybe index firstDeleted)
    Deleted -> go (next index) (firstDeleted <|> Just index)
    Occupied storedKey value
      | storedKey == key -> Found index value
      | otherwise -> go (next index) firstDeleted
  next index = (index + 1) `mod` capacity

lookup :: (Hashable key) => key -> Dict key value -> Maybe value
lookup key (Dict _ _ slots) =
  case probe key slots of
    Found _ value -> Just value
    Vacant _ -> Nothing

-- | Добавляем пару или заменяем значение по ключу.
insert :: (Hashable key) => key -> value -> Dict key value -> Dict key value
insert key value dict@(Dict live used slots) = case probe key slots of
  Found index _ -> Dict live used (write index)
  Vacant index -> case Seq.index slots index of
    Empty
      | used == capacity `div` 2 -> insert key value (rehash newCapacity dict)
      | otherwise -> Dict (live + 1) (used + 1) (write index)
    _ -> Dict (live + 1) used (write index)
 where
  write index = Seq.update index (Occupied key value) slots
  capacity = Seq.length slots
  -- Если пар мало, достаточно убрать метки удаления.
  newCapacity
    | live < capacity `div` 4 = capacity
    | otherwise = 2 * capacity

-- | Заново вставляем пары, так как при смене ёмкости меняются индексы.
rehash :: (Hashable key) => Int -> Dict key value -> Dict key value
rehash capacity = foldl' (\dict key value -> insert key value dict) (emptyWithCapacity capacity)

-- | Метка удаления сохраняет доступ к следующим ключам при коллизии.
delete :: (Hashable key) => key -> Dict key value -> Dict key value
delete key dict@(Dict live used slots) = case probe key slots of
  Found index _ -> Dict (live - 1) used (Seq.update index Deleted slots)
  Vacant _ -> dict

fromList :: (Hashable key) => [(key, value)] -> Dict key value
fromList = Foldable.foldl' (\dict (key, value) -> insert key value dict) empty

map :: (a -> b) -> Dict key a -> Dict key b
map transform (Dict live used slots) = Dict live used (fmap mapSlot slots)
 where
  mapSlot Empty = Empty
  mapSlot Deleted = Deleted
  mapSlot (Occupied key value) = Occupied key (transform value)

filter :: (Hashable key) => (key -> value -> Bool) -> Dict key value -> Dict key value
filter keep = foldl' step empty
 where
  step dict key value
    | keep key value = insert key value dict
    | otherwise = dict

-- | Левая свёртка по парам словаря.
foldl' :: (acc -> key -> value -> acc) -> acc -> Dict key value -> acc
foldl' combine initial (Dict _ _ slots) = Foldable.foldl' step initial slots
 where
  step acc (Occupied key value) = combine acc key value
  step acc _ = acc

-- | Правая свёртка по парам словаря.
foldr :: (key -> value -> acc -> acc) -> acc -> Dict key value -> acc
foldr combine initial (Dict _ _ slots) = Foldable.foldr step initial slots
 where
  step (Occupied key value) rest = combine key value rest
  step _ rest = rest

instance (Hashable key, Eq value) => Eq (Dict key value) where
  left == right =
    size left == size right
      && foldr (\key value rest -> lookup key right == Just value && rest) True left

instance (Hashable key) => Semigroup (Dict key value) where
  left <> right = foldl' (\dict key value -> insert key value dict) right left

instance (Hashable key) => Monoid (Dict key value) where
  mempty = empty
