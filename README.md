# Лабораторная работа №2. Haskell: словарь с открытой адресацией

- Студент: Пряничников Кирилл Сергеевич
- Группа: P3420
- ИСУ: 339057
- Язык: Haskell (GHC 9.14.1, GHC2024)
- Вариант: `oa-dict` (OpenAddress Hashmap), QuickCheck

## Файлы проекта

- `src/OADict.hs` содержит типы данных словаря и реализацию его операций.
- `test/Spec.hs` содержит модульные тесты и свойства QuickCheck.
- `fp-lab2.cabal` описывает библиотеку, тесты и зависимости; `cabal.project` фиксирует версии
  зависимостей QuickCheck.

## Словарь с открытой адресацией

**Условие.** Реализовать неизменяемый полиморфный словарь с открытой адресацией.
Словарь должен поддерживать добавление и удаление, поиск, `map`, `filter`,
левую и правую свёртки, сравнение по содержимому и операции моноида.
Внутреннее представление должно быть скрыто от пользователя библиотеки.
Для проверки нужны модульные тесты и не менее трёх свойств, включая законы моноида.

**Идея.** Пара из ключа и значения хранится в ячейке таблицы. Индекс вычисляется по хешу ключа.
Если ячейка занята другим ключом, проверяются следующие ячейки по кругу (линейное пробирование).
При удалении ставится специальная метка, чтобы сохранить возможность найти другие ключи.
При повторной вставке ключа его значение заменяется; отсутствующему ключу соответствует `Nothing`.

### Представление словаря

```haskell
data Slot key value = Empty | Deleted | Occupied key value

-- При смене типа ключа может измениться его хеш.
type role Dict nominal representational

-- live — число пар, used — число пар и меток удаления.
data Dict key value = Dict !Int !Int !(Seq (Slot key value))

data Probe value = Found !Int value | Vacant !Int
```

`Empty` — свободная ячейка, `Deleted` — метка удаления, `Occupied` — пара из ключа и значения.
Таблица хранится в `Data.Sequence`: обновление ячейки создаёт новую версию последовательности,
переиспользуя неизменившиеся части. В `Dict` хранятся два счётчика: число пар (`live`) и число
непустых ячеек, включая метки удаления (`used`). Начальная ёмкость — 8. Модуль экспортирует тип `Dict` без конструктора.
Вспомогательные типы `Slot` и `Probe` скрыты. Номинальная роль ключа не позволяет через
`coerce` поменять тип ключа и тем самым нарушить размещение по хешу.

### Поиск

```haskell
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
```

`probe` начинает с `hash key mod capacity` и переходит к следующему индексу через `mod`.
При встрече `Deleted` запоминается индекс первой ячейки с меткой удаления, но поиск продолжается: такой же ключ
может находиться дальше. При встрече `Empty` ключ отсутствует. `lookup` возвращает
`Just value` при `Found`, иначе — `Nothing`.

Если проверено $p$ ячеек, поиск занимает $O(p \log C)$, где $C$ — ёмкость таблицы.
Индексирование `Seq` занимает до $O(\log C)$; при коллизиях $p$ может вырасти до $O(C)$.
Стоимость хеширования и сравнения ключей учитывается отдельно.

### Вставка и расширение таблицы

```haskell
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
```

Если ключ найден, меняется только значение. Вставка в `Deleted` увеличивает `live`,
а вставка в `Empty` — оба счётчика. Перед занятием новой пустой ячейки таблица перестраивается,
если половина ячеек уже занята парами и метками удаления. Если живых пар меньше четверти ёмкости,
достаточно очистить метки удаления; иначе ёмкость удваивается. `rehash` переносит пары
повторной вставкой, поскольку индексы при другой ёмкости могут измениться.

Одиночное обновление ячейки стоит $O(\log C)$. При хорошем распределении хешей
перестроение требует $O(C+n\log C)$ для $n$ живых пар. При одинаковых хешах число проб
при переносе может достигать $O(n^2)$, каждое обращение к ячейке стоит до $O(\log C)$.
В таблице не более половины непустых ячеек, поэтому `probe` обязательно встретит `Empty`,
если не найдёт ключ раньше.

### Удаление

```haskell
delete :: (Hashable key) => key -> Dict key value -> Dict key value
delete key dict@(Dict live used slots) = case probe key slots of
  Found index _ -> Dict (live - 1) used (Seq.update index Deleted slots)
  Vacant _ -> dict
```

При удалении ячейка помечается как `Deleted`, чтобы не разрывать цепочку пробирования.
Уменьшается только число живых пар. Если ключ отсутствует, возвращается исходный словарь.

Например, при ёмкости 8 ключи с хешами 1, 9 и 17 начинают пробирование с индекса 1,
а занимают ячейки 1, 2 и 3. Если удалить второй ключ, поиск третьего должен пройти через
метку в ячейке 2.

### Отображение map и фильтрация

```haskell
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
```

`map` меняет только значения в занятых ячейках, при этом тип значения может измениться.
Ключи и расположение пар сохраняются. `filter` сворачивает исходный словарь в новый,
вставляя только пары, для которых условие истинно. `fromList` аналогично вставляет пары слева направо;
при повторе ключа остаётся последнее значение.

### Левая и правая свёртки

```haskell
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
```

Свёртки пропускают `Empty` и `Deleted`, передавая функции только ключ, значение и аккумулятор.
`foldl'` вычисляет промежуточный аккумулятор до слабой головной нормальной формы (WHNF).
`foldr` может не вычислять оставшуюся часть, если функция её не использует.
Порядок обхода определяется размещением пар и может измениться после перестроения.
Полная свёртка и полное отображение обходят $O(C)$ ячеек, а фильтрация дополнительно
вставляет отобранные пары.

### Сравнение словарей

```haskell
instance (Hashable key, Eq value) => Eq (Dict key value) where
  left == right =
    size left == size right
      && foldr (\key value rest -> lookup key right == Just value && rest) True left
```

Сначала сравниваются размеры, затем для каждой пары из первого словаря проверяется наличие
той же пары во втором. Не требуется приводить словари к спискам и сортировать их.
Для разных размеров сравнение заканчивается за $O(1)$; для равных словарей при хорошем
распределении хешей требуется $O(C_1+n\log C_2)$.

### Моноид

```haskell
instance (Hashable key) => Semigroup (Dict key value) where
  left <> right = foldl' (\dict key value -> insert key value dict) right left

instance (Hashable key) => Monoid (Dict key value) where
  mempty = empty
```

`left <> right` вставляет пары из первого словаря во второй, поэтому при совпадении ключей
сохраняется значение из `left`. Если объединить три словаря с разной расстановкой скобок,
для каждого ключа будет выбрано значение из первого словаря, в котором он присутствует.
Таким образом, объединение ассоциативно. `mempty` — пустой словарь, нейтральный с обеих сторон.

## Запуск и проверка

Для запуска из корня репозитория нужны `make`, GHC 9.14.1, Cabal 3.18.2.0,
HLint 3.10 и Fourmolu 0.21.0.0, доступные в `PATH`.

```bash
make repl
make check
```

`make repl` запускает GHCi с библиотекой, `make check` проверяет форматирование
исходников и Haskell-вставок README, запускает HLint, сборку и тесты.
По умолчанию Makefile берёт программы из `PATH`; пути можно задать переменными
`CABAL`, `GHC`, `HLINT` и `FOURMOLU`. При сборке используются
`-Wall -Wextra -Werror`. GitHub Actions настроен на `make check` при `push`.

### Тесты

Модульные тесты проверяют вставку, перезапись, поиск и удаление при коллизиях,
повторное использование меток, расширение, равенство, `map`, `filter` и свёртки.
Отдельно проверяется, что исходная версия словаря остаётся доступной после обновления.

Эталоном для тестов свойств служит `Data.Map.Strict`. QuickCheck генерирует
последовательности вставок и удалений; после каждой операции проверяется совпадение
размера, содержимого и результатов поиска с эталоном.

```haskell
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
```

У ключей `Key 1 2` и `Key 1 3` одинаковый хеш, но разные вторые числа.
Так можно проверить, что словарь различает ключи при коллизии. При обнаружении ошибки
QuickCheck сокращает пример с помощью `shrink`.

Для проверки ассоциативности генерируются три словаря из списков пар:

```haskell
propAssociative :: [(Key, Int)] -> [(Key, Int)] -> [(Key, Int)] -> Bool
propAssociative xs ys zs = (x <> y) <> z == x <> (y <> z)
 where
  x = Dict.fromList xs
  y = Dict.fromList ys
  z = Dict.fromList zs
```

Остальные свойства проверяют `map`, `filter`, обе свёртки, равенство, объединение
и оба закона нейтральности.

### Результаты тестирования

При локальном запуске прошли все 20 модульных тестов. Для каждого из восьми свойств
QuickCheck проверил 400 сгенерированных примеров, всего 3200. Первые строки вывода:

```text
Модульные тесты: 20/20
Вставки и удаления — сверка с Data.Map
+++ OK, passed 400 tests.
```

По отчёту HPC в модуле `OADict` выполнены 212 из 212 выражений и 24 из 24 альтернатив
сопоставления с образцом. Для защитных условий покрыты 4 из 8 исходов. Покрытие показывает,
какие части кода выполнялись, но само по себе не доказывает корректность.

## Выводы

Неизменяемая последовательность позволяет сохранять предыдущие версии словаря и
обновлять отдельные ячейки, но доступ по индексу через `Seq` дороже, чем в обычном массиве.
Линейное пробирование легко выразить хвостовой рекурсией; удаление усложняет вставку,
поскольку после удалённой ячейки всё ещё может встретиться ключ, который нужно обновить.

Свёртку удалось переиспользовать для фильтрации, перестроения таблицы и объединения
словарей. При объединении с приоритетом левого операнда порядок словарей влияет на результат,
но расстановка скобок не влияет.

Модульные тесты проверяют заранее выбранные ситуации, в том числе удаление при коллизии.
QuickCheck дополняет их случайными последовательностями операций и сравнивает результаты
с библиотечным словарём через общедоступные операции словаря.
