-- Задание 1
-- Реализуйте функцию, находящую сумму и количество цифр десятичной записи заданного целого числа.

-- sum'n'count :: Integer -> (Integer, Integer)
-- sum'n'count x = ...

-- Пример использования
-- sum'n'count (-39)

sumRec :: Integer -> Integer -> Integer -> (Integer, Integer)
sumRec x summ count
  | x == 0 = (summ, count)
  | otherwise = sumRec (x `div` 10) (summ + (x `mod` 10)) (count + 1)

sum'n'count :: Integer -> (Integer, Integer)
sum'n'count x = sumRec (abs x) 0 0

main :: IO ()
main = print (sum'n'count (-39))