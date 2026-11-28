-- Функция multSecond, перемножающая вторые элементы пар, реализована следующим образом
-- multSecond = g 'on' h
-- g = undefined
-- h = undefined
-- Напишите реализацию функций g и ћ.

-- Пример использования
-- multSecond ('A', 2) ('B', 7) -> 14

import Data.Function (on)

multSecond :: (Char, Integer) -> (Char, Integer) -> Integer
multSecond par1 par2 = (g `on` h) par1 par2

g :: Integer -> Integer -> Integer
g x y = x * y

h :: (Char, Integer) -> Integer
h (_, num) = num

main :: IO ()
main = print (multSecond ('A', 2) ('B', 7))
