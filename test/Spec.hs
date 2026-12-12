module Main (main) where

import Control.Monad (forM, unless)
import Data.Hashable (Hashable (..))
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import OADict qualified as Dict
import System.Exit (exitFailure)
import Test.QuickCheck (
  Arbitrary (..),
  Property,
  chooseInt,
  conjoin,
  counterexample,
  frequency,
  isSuccess,
  maxSuccess,
  property,
  quickCheckWithResult,
  stdArgs,
  (===),
 )

-- Хеш зависит только от первого числа, а равенство — от обоих.
data Key = Key Int Int
  deriving (Eq, Ord, Show)

instance Hashable Key where
  hashWithSalt _ (Key home _) = home

collide :: Int -> Key
collide = Key (-1)

-- В трёх случаях из четырёх выбираем ключ с хешем −1.
instance Arbitrary Key where
  arbitrary = frequency [(3, collide <$> number), (1, Key <$> number <*> number)]
   where
    number = chooseInt (-16, 16)
  shrink (Key home number) = [Key home smaller | smaller <- shrink number]

data Edit = Put Key Int | Remove Key
  deriving (Show)

instance Arbitrary Edit where
  arbitrary = frequency [(2, Put <$> arbitrary <*> arbitrary), (1, Remove <$> arbitrary)]
  shrink (Put key value) = [Put otherKey otherValue | (otherKey, otherValue) <- shrink (key, value)]
  shrink (Remove key) = Remove <$> shrink key

main :: IO ()
main = do
  let failures = [name | (name, ok) <- unitTests, not ok]
      passed = length unitTests - length failures
  mapM_ (putStrLn . ("Ошибка: " ++)) failures
  putStrLn ("Модульные тесты: " ++ show passed ++ "/" ++ show (length unitTests))
  results <- forM properties $ \(name, check) -> do
    putStrLn name
    quickCheckWithResult stdArgs{maxSuccess = 400} check
  unless (null failures && all isSuccess results) exitFailure

unitTests :: [(String, Bool)]
unitTests =
  [ ("Поиск в пустом словаре", isNothing (Dict.lookup (collide 1) blank))
  ,
    ( "Переход с последней ячейки на первую при коллизии"
    , map (`Dict.lookup` original) keys == map Just ["a", "b", "c"]
    )
  ,
    ( "Поиск за меткой удаления"
    , Dict.lookup (collide 3) deleted == Just "c"
    )
  , ("Поиск удалённого ключа", isNothing (Dict.lookup (collide 1) deleted))
  , ("Исходный словарь после удаления и обновления", Dict.lookup (collide 1) original == Just "a")
  ,
    ( "Обновление ключа за меткой удаления без дубликата"
    , Dict.size updated == 2 && Dict.lookup (collide 3) updated == Just "new"
    )
  ,
    ( "Вставка после удаления с сохранением остальных пар"
    , asMap reused == Map.fromList [(collide 2, "b"), (collide 3, "c"), (collide 4, "d")]
    )
  , ("Удаление отсутствующего ключа", Dict.size (Dict.delete (collide 8) original) == 3)
  ,
    ( "Поиск всех ключей после расширения"
    , map (\key -> Dict.lookup (collide key) grown) [1 .. 64] == map Just [1 .. 64]
    )
  ,
    ( "Сохранение пары при очистке меток удаления"
    , asMap compacted == Map.fromList [(Key 3 3, 3), (Key 6 6, 6)]
    )
  ,
    ( "Минимальный и максимальный ключи типа Int"
    , map (`Dict.lookup` extremes) [minBound, maxBound] == [Just "lo", Just "hi"]
    )
  ,
    ( "Повтор ключа в fromList — остаётся последнее значение"
    , Dict.lookup (collide 1) duplicates == Just "last"
    )
  ,
    ( "map меняет тип значений и пропускает удалённые пары"
    , asMap (Dict.map length deleted) == Map.fromList [(collide 2, 1), (collide 3, 1)]
    )
  , ("filter учитывает и ключ, и значение", asMap filtered == Map.singleton (collide 3) "c")
  ,
    ( "Левая свёртка с вычитанием"
    , Dict.foldl' (\acc _ value -> acc - value) (0 :: Int) threeNumbers == -6
    )
  ,
    ( "Правая свёртка с вычитанием"
    , Dict.foldr (\_ value acc -> value - acc) 0 threeNumbers == foldr (-) 0 foldValues
    )
  ,
    ( "Равенство при разной ёмкости и наличии меток удаления"
    , shrunkContent == Dict.fromList [(collide 2, 2), (collide 1, 1)]
    )
  ,
    ( "Одинаковые ключи с разными значениями"
    , original /= Dict.insert (collide 2) "other" original
    )
  ,
    ( "Разные ключи при одинаковом числе пар"
    , original /= Dict.insert (collide 4) "c" (Dict.delete (collide 3) original)
    )
  ,
    ( "При совпадении ключей берётся значение слева"
    , Dict.lookup (collide 3) (updated <> original) == Just "new"
    )
  ]
 where
  blank = Dict.empty :: Dict.Dict Key String
  keys = map collide [1 .. 3]
  original = Dict.fromList (zip keys ["a", "b", "c"])
  deleted = Dict.delete (collide 1) original
  updated = Dict.insert (collide 3) "new" deleted
  reused = Dict.insert (collide 4) "d" deleted
  grown = Dict.fromList [(collide number, number) | number <- [1 .. 64]]
  shrunkContent = foldl (flip Dict.delete) grown (map collide [3 .. 64])
  spread = Dict.fromList [(Key index index, index) | index <- [0 .. 3]]
  sparse = foldl (flip Dict.delete) spread [Key 0 0, Key 1 1, Key 2 2]
  compacted = Dict.insert (Key 6 6) 6 sparse
  extremes = Dict.fromList [(minBound :: Int, "lo"), (maxBound, "hi")]
  duplicates = Dict.fromList [(collide 1, "first"), (collide 1, "last")]
  filtered = Dict.filter (\key value -> key /= collide 1 && value == "c") original
  threeNumbers = Dict.fromList (zip keys [1 .. 3])
  foldValues = reverse (Dict.foldl' (\acc _ value -> value : acc) [] threeNumbers)

properties :: [(String, Property)]
properties =
  [ ("Вставки и удаления — сверка с Data.Map", property propTrace)
  , ("Отображение и фильтрация — сверка с Data.Map", property propMapFilter)
  , ("Обе свёртки обходят каждую пару ровно один раз", property propFolds)
  , ("Сравнение словарей — сверка с Data.Map", property propEquality)
  , ("Объединение — сверка с Data.Map", property propUnion)
  , ("Ассоциативность объединения", property propAssociative)
  , ("Нейтральность пустого словаря слева", property propLeftIdentity)
  , ("Нейтральность пустого словаря справа", property propRightIdentity)
  ]

asMap :: (Ord key) => Dict.Dict key value -> Map.Map key value
asMap = Map.fromList . Dict.foldr (\key value rest -> (key, value) : rest) []

-- После каждого шага сравниваем наш словарь с Data.Map.
propTrace :: [Edit] -> Property
propTrace = go Dict.empty Map.empty
 where
  go _ _ [] = property True
  go actual model (edit : rest) =
    let (key, nextActual, nextModel) = case edit of
          Put k value -> (k, Dict.insert k value actual, Map.insert k value model)
          Remove k -> (k, Dict.delete k actual, Map.delete k model)
     in counterexample ("После операции " ++ show edit) $
          conjoin
            [ Dict.size nextActual === Map.size nextModel
            , asMap nextActual === nextModel
            , Dict.lookup key nextActual === Map.lookup key nextModel
            , conjoin [Dict.lookup k nextActual === Just value | (k, value) <- Map.toList nextModel]
            , go nextActual nextModel rest
            ]

propMapFilter :: [(Key, Int)] -> Property
propMapFilter pairs =
  conjoin
    [ asMap (Dict.map show actual) === Map.map show model
    , asMap (Dict.filter keep actual) === Map.filterWithKey keep model
    ]
 where
  actual = Dict.fromList pairs
  model = Map.fromList pairs
  keep (Key home _) value = even home == even value

propFolds :: [(Key, Int)] -> Property
propFolds pairs =
  conjoin
    [ reverse left === right
    , Map.fromList right === model
    , length right === Map.size model
    ]
 where
  dict = Dict.fromList pairs
  model = Map.fromList pairs
  left = Dict.foldl' (\acc key value -> (key, value) : acc) [] dict
  right = Dict.foldr (\key value acc -> (key, value) : acc) [] dict

propEquality :: [(Key, Int)] -> [(Key, Int)] -> Property
propEquality leftPairs rightPairs =
  conjoin
    [ (left == right) === (leftModel == rightModel)
    , (left == same) === True
    ]
 where
  left = Dict.fromList leftPairs
  right = Dict.fromList rightPairs
  leftModel = Map.fromList leftPairs
  rightModel = Map.fromList rightPairs
  same = Dict.fromList (Map.toDescList leftModel)

propUnion :: [(Key, Int)] -> [(Key, Int)] -> Property
propUnion left right =
  asMap (Dict.fromList left <> Dict.fromList right)
    === Map.union (Map.fromList left) (Map.fromList right)

propAssociative :: [(Key, Int)] -> [(Key, Int)] -> [(Key, Int)] -> Bool
propAssociative xs ys zs = (x <> y) <> z == x <> (y <> z)
 where
  x = Dict.fromList xs
  y = Dict.fromList ys
  z = Dict.fromList zs

propLeftIdentity :: [(Key, Int)] -> Bool
propLeftIdentity pairs = mempty <> dict == dict
 where
  dict = Dict.fromList pairs

propRightIdentity :: [(Key, Int)] -> Bool
propRightIdentity pairs = dict <> mempty == dict
 where
  dict = Dict.fromList pairs
