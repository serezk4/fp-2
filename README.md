# Лабораторная работа №2

**Дисциплина:** Функциональное программирование

**Тема:** Пользовательские типы данных, полиморфизм, рекурсивные алгоритмы, unit и property-based тестирование

**Выполнил:** Дорохин Сергей Константинович, группа P3411, ИСУ 412934

**Преподаватель:** Пенской Александр Владимирович

**Вариант:** avl-dict - словарь (Dict) на AVL-дереве

**Язык:** Haskell (GHC 9.6)

Университет ИТМО, факультет программной инженерии и компьютерной техники (ПИиКТ), Санкт-Петербург, 2026

---

## Требования

Нужно реализовать неизменяемый полиморфный словарь `Dict k v` поверх AVL-дерева. Требуется:

- добавление и удаление элементов;
- фильтрация;
- отображение (`map`);
- левая и правая свёртки;
- структура - моноид;
- эффективное сравнение на уровне API (не через сортировку списков);
- представление не должно "протекать" в API;
- unit-тесты и property-based тесты (не меньше трёх свойств, включая свойства моноида).

Сверх минимума в варианте сделан упор на корректность (validity) самого дерева: property-тесты проверяют инварианты AVL после произвольных последовательностей операций.

## Структура проекта

```
src/AvlDict.hs            публичное API словаря и инстансы классов
src/AvlDict/Internal.hs   AVL-дерево: балансировка, link/split, курсор, проверка инвариантов (скрыт)
app/Main.hs               небольшая демонстрация
test/Main.hs              тесты: tasty + HUnit + Hedgehog
lab2.cabal                сборка
```

Сборка и запуск (нужны GHC и cabal, например через ghcup):

```
cabal run lab2
cabal test
```

## Ключевые элементы реализации

### Представление и скрытие

Узел хранит высоту и размер поддерева, поэтому `size` работает за O(1). Поля строгие, значения ленивые.

```haskell
newtype Dict k v = Dict (Tree k v)

data Tree k v
  = Leaf
  | Node !Int !Int !(Tree k v) !k v !(Tree k v)
```

Модуль `AvlDict` экспортирует `Dict` без конструктора, а `AvlDict.Internal` вынесен в `other-modules` и снаружи пакета не виден вообще. Поэтому пользователь (и тесты) не может ни разобрать дерево, ни собрать несбалансированное. Для проверки инвариантов наружу отдаётся только `valid :: Ord k => Dict k v -> Bool`, так же как `Data.Map.valid` в `containers`.

### Балансировка

Все изменения дерева проходят через `node` (пересчёт кэшей) и `balance` (одинарный или двойной поворот):

```haskell
balance l k v r
  | d > 1 = rotateR (node (if skew l < 0 then rotateL l else l) k v r)
  | d < -1 = rotateL (node l k v (if skew r > 0 then rotateR r else r))
  | otherwise = node l k v r
  where
    d = height l - height r
```

Повороты написаны сопоставлением с образцом. Двойной поворот - это поворот ребёнка, а потом корня.

```haskell
rotateR (Node _ _ (Node _ _ ll lk lv lr) k v r) = node ll lk lv (node lr k v r)
rotateR t = t
```

### Добавление и удаление

Обычный спуск по дереву, на обратном пути - `balance`. Старое дерево не меняется: копируется только путь от корня до места изменения, O(log n) новых узлов, остальное разделяется между версиями.

```haskell
insertWith f k v = go
  where
    go Leaf = node Leaf k v Leaf
    go (Node h s l kx x r) = case compare k kx of
      LT -> balance (go l) kx x r
      GT -> balance l kx x (go r)
      EQ -> Node h s l k (f v x) r

delete k = go
  where
    go Leaf = Leaf
    go (Node _ _ l kx x r) = case compare k kx of
      LT -> balance (go l) kx x r
      GT -> balance l kx x (go r)
      EQ -> merge l r
```

### link, split и объединение

Основа для фильтрации и объединения - `link`: склейка двух деревьев любой высоты через ключ. Спускаемся по краю более высокого дерева, пока высоты не сравняются, и балансируем на подъёме.

```haskell
link l@(Node hl _ ll lk lv lr) k v r
  | hl > height r + 1 = balance ll lk lv (link lr k v r)
link l k v r@(Node hr _ rl rk rv rr)
  | hr > height l + 1 = balance (link l k v rl) rk rv rr
link l k v r = node l k v r
```

Через `link` и `split` объединение получается рекурсией "разделяй и властвуй" без перестройки дерева с нуля:

```haskell
unionWith f (Node _ _ l1 k v1 r1) t2 =
  let (l2, m, r2) = split k t2
   in link (unionWith f l1 l2) k (maybe v1 (f v1) m) (unionWith f r1 r2)
```

Фильтрация работает за O(n): поддеревья фильтруются рекурсивно и склеиваются обратно.

```haskell
filterWithKey p (Node _ _ l k v r)
  | p k v = link l' k v r'
  | otherwise = merge l' r'
  where
    l' = filterWithKey p l
    r' = filterWithKey p r
```

### Отображение и свёртки

`map` не меняет ключи, значит форма дерева та же, балансировка не нужна. Свёртки обходят дерево в порядке возрастания ключей.

```haskell
mapWithKey f (Node h s l k v r) = Node h s (mapWithKey f l) k (f k v) (mapWithKey f r)

foldrWithKey f = go
  where
    go acc Leaf = acc
    go acc (Node _ _ l k v r) = go (f k v (go acc r)) l

foldlWithKey f = go
  where
    go acc Leaf = acc
    go acc (Node _ _ l k v r) = go (f (go acc l) k v) r
```

### Моноид

Операция - левостороннее объединение (при совпадении ключа берётся значение слева), нейтральный элемент - пустой словарь. Объединение ассоциативно и `empty` с обеих сторон ничего не меняет, это проверяется property-тестами.

```haskell
instance (Ord k) => Semigroup (Dict k v) where
  (<>) = union

instance (Ord k) => Monoid (Dict k v) where
  mempty = empty
```

### Сравнение

Одинаковое содержимое может лежать в деревьях разной формы (зависит от порядка вставок), поэтому сравнивать узлы нельзя. Сравнение идёт по содержимому: два курсора параллельно обходят деревья по возрастанию ключей и останавливаются на первом отличии. Курсор - это стек узлов, у которых ещё не выдан ключ, он занимает O(log n) памяти. Сортировки нет вообще (обход дерева уже упорядочен), промежуточных списков тоже. Перед обходом сравниваются размеры за O(1).

```haskell
data Cursor k v = Done | Step k v (Tree k v) (Cursor k v)

next (Step k v r c) = Just (k, v, pushLeft r c)

instance (Eq k, Eq v) => Eq (Dict k v) where
  Dict a == Dict b = T.size a == T.size b && go (T.cursor a) (T.cursor b)
    where
      go x y = case (T.next x, T.next y) of
        (Nothing, Nothing) -> True
        (Just (k1, v1, x'), Just (k2, v2, y')) -> k1 == k2 && v1 == v2 && go x' y'
        _ -> False
```

`Ord` устроен так же и даёт лексикографический порядок по парам, как у `Data.Map`.

### Совместимость со стандартными классами

Все операции написаны вручную, а инстансы `Functor`, `Foldable`, `Traversable`, `Show` просто вызывают их. За счёт этого к словарю применимы `fmap`, `sum`, `length`, `elem`, `maximum`, `traverse` и т.д.

```haskell
instance Foldable (Dict k) where
  foldr = foldr
  foldl = foldl
  length = size
  null = null
  toList = elems
```

## Тестирование

Тесты в `test/Main.hs`, `tasty` + `HUnit` + `Hedgehog`. Тесты видят только публичное API `AvlDict`: внутренний модуль им недоступен, инварианты проверяются через `valid`.

**Unit-тесты** (22): пустой словарь, вставка и замена, `insertWith`, удаление (в том числе отсутствующего ключа), `member`/`adjust`/`findWithDefault`, порядок ключей, фильтрация, отображение, порядок левой и правой свёрток, левостороннее объединение, `unionWith`, равенство деревьев разной формы, `Ord`, `Show`, инстансы `Functor`/`Foldable`/`Traversable`, полиморфные ключи (`String`, `Maybe Char`), баланс после 1000 вставок по возрастанию (худший случай для несбалансированного дерева).

**Property-based тесты** (Hedgehog, по 100 случайных входов):

1. моноид: левая единица, правая единица, ассоциативность;
2. инварианты AVL после любой последовательности операций: генерируется до 200 случайных `insert`/`delete`/`filter`/`union`, после каждого шага проверяется `valid` - упорядоченность ключей, `|высота l - высота r| <= 1` в каждом узле, верные кэши высоты и размера;
3. та же последовательность операций даёт тот же результат, что модель на отсортированном списке пар;
4. `lookup` после `insert` и `delete`;
5. равенство не зависит от порядка вставки;
6. `==` и `compare` совпадают со сравнением `toList`;
7. законы функтора;
8. `filter` оставляет ровно подходящие пары и дерево остаётся валидным;
9. свёртки идут по возрастанию ключей, проверено на некоммутативной операции `-`.

Отчёт `cabal test --test-show-details=direct` (33 теста: 22 unit, 11 свойств по 100 случайных входов = 1100 проверок):

```
lab2
  unit
    empty:                                       OK
    singleton:                                   OK
    insert and lookup:                           OK
    insert replaces value:                       OK
    insertWith combines new and old:             OK
    delete:                                      OK
    member, findWithDefault, adjust:             OK
    toList is sorted by key:                     OK
    fromList keeps the last duplicate:           OK
    filter:                                      OK
    map:                                         OK
    foldr and foldl order:                       OK
    union is left-biased:                        OK
    unionWith:                                   OK
    mempty:                                      OK
    equality ignores tree shape:                 OK
    inequality:                                  OK
    ordering:                                    OK
    show:                                        OK
    Functor, Foldable, Traversable:              OK
    polymorphic keys and values:                 OK
    sorted inserts keep the tree balanced:       OK
  properties
    monoid
      left identity:                             OK
          passed 100 tests.
      right identity:                            OK
          passed 100 tests.
      associativity:                             OK
          passed 100 tests.
    AVL invariants hold after any operations:    OK (0.03s)
        passed 100 tests.
    agrees with list model:                      OK (0.04s)
        passed 100 tests.
    lookup after insert:                         OK
        passed 100 tests.
    equality does not depend on insertion order: OK
        passed 100 tests.
    Eq and Ord agree with toList:                OK
        passed 100 tests.
    functor laws:                                OK
        passed 100 tests.
    filter keeps exactly matching pairs:         OK
        passed 100 tests.
    folds traverse keys in ascending order:      OK
        passed 100 tests.

All 33 tests passed (0.11s)
```

Статические проверки: `-Wall` (в CI вместе с `-Werror`), `hlint`, форматирование `ormolu`. CI в `.github/workflows/ci.yml` на каждый push проверяет формат и линтер, собирает проект GHC 9.6.7, запускает тесты и демо.

Вывод `cabal run lab2`:

```
fromList [("alice",31),("bob",25),("carol",19)]
(Just 31,Nothing)
fromList [("alice",31),("bob",25),("carol",19),("eve",28)]
fromList [("alice",31),("carol",19)]
fromList [("alice",31),("bob",25)]
fromList [("alice",62),("bob",50),("carol",38)]
(75,[19,25,31])
fromList [("alice",31),("bob",25),("carol",19),("dave",42)]
True
```

## Сложность

| операция | время |
|---|---|
| `lookup`, `insert`, `delete`, `member` | O(log n) |
| `size`, `null`, `empty`, `singleton` | O(1) |
| `map`, `filter`, `foldr`, `foldl`, `toList` | O(n) |
| `union` | O(m log(n/m + 1)) |
| `==`, `compare` | O(n), память O(log n) |

## Выводы

**Алгебраические типы и сопоставление с образцом** очень хорошо подходят для деревьев. Повороты AVL, которые в императивном языке требуют аккуратной перестановки указателей, здесь записываются одной строкой: слева образец "как было", справа - "как стало". Компилятор с `-Wall` проверяет, что разобраны все случаи.

**Неизменяемость** далась почти бесплатно. Каждая операция возвращает новое дерево, но копируется только путь от корня, остальные узлы общие. Старые версии словаря остаются рабочими, что удобно в тестах: можно сравнивать "до" и "после" без копирования.

**Скрытие представления** через модуль, который экспортирует тип без конструктора, - простой и надёжный способ гарантировать инварианты: собрать несбалансированное дерево снаружи невозможно. Даже тестам хватило публичного API и одной функции `valid`.

**Полиморфизм и классы типов.** Словарь параметризован ключом и значением, ограничение `Ord k` стоит только на операциях, которым нужно сравнение. Реализовав вручную небольшой набор функций и подключив их к `Functor`, `Foldable`, `Traversable`, `Semigroup`, `Monoid`, я получил совместимость со всей стандартной библиотекой.

**Property-based тесты** оказались полезнее unit-тестов для структуры данных. Модель на списке и проверка инвариантов после случайных последовательностей операций покрывают гораздо больше ситуаций, чем можно перебрать руками, а Hedgehog при падении сам ужимает пример до минимального.

**Сравнение через курсор** показало, что "эффективно" и "по содержимому" не противоречат друг другу: не нужно ни приводить деревья к одной форме, ни сортировать списки, достаточно ленивого обхода с ранним выходом.
