-- Вариант 1
-- Реализовать на Хаскеле набор предикатов работы с множествами.
-- Каждый предикат должен вычислять сложность выполнения самого себя.
-- 1.Для произвольных двух множеств проверить, что все положительные элементы первого множества содержатся во втором.
-- 2.Для двух заданных множеств  проверить, что все отрицательные элементы первого не содержатся во втором.
-- 3.Подсчет числа элементов множества, больших всех элементов второго множества.
-- 4.Вывод на экран элементов множества.
-- 5.Поиск максимального среди тех элементов множества, которые больше заданного числа 
-- Примечание.
-- Для представления множеств использовать двоичные деревья. 

data Tree = Empty | Node Tree Int Tree

-- Добавить элемент в дерево
insert :: Int -> Tree -> Tree
insert x Empty = Node Empty x Empty
insert x (Node left value right) =
  if x < value then Node (insert x left) value right
  else if x > value then Node left value (insert x right)
  else Node left value right

-- Построить дерево из списка
fromList :: [Int] -> Tree
fromList [] = Empty
fromList (x : xs) = insert x (fromList xs)

-- Все элементы дерева списком (по возрастанию)
elems :: Tree -> [Int]
elems tree = collect tree []
  where
    collect Empty rest = rest
    collect (Node left value right) rest =
      let rightValues = collect right rest
      in collect left (value : rightValues)

-- Есть ли x в дереве + сколько узлов посмотрели
member :: Int -> Tree -> (Bool, Int)
member _ Empty = (False, 0)
member x (Node left value right) =
  if x == value then (True, 1)
  else
    let next = if x < value then left else right
        (found, visits) = member x next
    in (found, visits + 1)

-- 1. Все положительные элементы A есть в B
task1 :: Tree -> Tree -> (Bool, Int)
task1 Empty _ = (True, 0)
task1 (Node left value right) b =
  let (leftOk, leftVisits) = task1 left b
      (rightOk, rightVisits) = task1 right b
      (valueOk, searchVisits) =
        if value > 0 then member value b else (True, 0)
  in (leftOk && valueOk && rightOk, 1 + leftVisits + rightVisits + searchVisits)

-- 2. Все отрицательные элементы A НЕ содержатся в B
task2 :: Tree -> Tree -> (Bool, Int)
task2 Empty _ = (True, 0)
task2 (Node left value right) b =
  let (leftOk, leftVisits) = task2 left b
      (rightOk, rightVisits) = task2 right b
      (found, searchVisits) =
        if value < 0 then member value b else (False, 0)
  in (leftOk && not found && rightOk, 1 + leftVisits + rightVisits + searchVisits)

-- Возвращает (максимум, сколько узлов посмотрели); для пустого дерева Nothing.
treeMax :: Tree -> (Maybe Int, Int)
treeMax Empty = (Nothing, 0)
treeMax (Node _ value Empty) = (Just value, 1)
treeMax (Node _ _ right) =
  let (result, visits) = treeMax right
  in (result, visits + 1)

-- Сколько элементов дерева больше m + сколько узлов посмотрели.
countGreater :: Int -> Tree -> (Int, Int)
countGreater _ Empty = (0, 0)
countGreater threshold (Node left value right) =
  let (rightCount, rightVisits) = countGreater threshold right
  in if value <= threshold then (rightCount, rightVisits + 1)
     else
       let (leftCount, leftVisits) = countGreater threshold left
       in (1 + leftCount + rightCount, 1 + leftVisits + rightVisits)

-- 3. Сколько элементов A больше всех элементов B
task3 :: Tree -> Tree -> (Int, Int)
task3 a b = case treeMax b of
  (Nothing, _) ->
    let size = length (elems a)
    in (size, size)
  (Just maxB, maxVisits) ->
    let (count, countVisits) = countGreater maxB a
    in (count, maxVisits + countVisits)

-- 4. Элементы для вывода и число посещённых узлов.
task4 :: Tree -> ([Int], Int)
task4 tree =
  let values = elems tree
  in (values, length values)

-- 5. Максимум среди элементов, больших n
task5 :: Int -> Tree -> (Maybe Int, Int)
task5 threshold tree = case treeMax tree of
  (Nothing, visits) -> (Nothing, visits)
  (Just value, visits) ->
    if value > threshold then (Just value, visits)
    else (Nothing, visits)

main :: IO ()
main = do
  let a = fromList [5, -3, 8, 1, -7, 10, 20]
      b = fromList [1, 5, 8, 10, 2, -1]

  print (task1 a b)
  print (task2 a b)
  print (task3 a b)
  print (task4 a)
  print (task5 6 a)
