module Part1.Tasks where

import Util (notImplementedYet)

-- синус числа (формула Тейлора)
mySin :: Double -> Double
mySin = notImplementedYet

-- косинус числа (формула Тейлора)
myCos :: Double -> Double
myCos = notImplementedYet

-- наибольший общий делитель двух чисел
myGCD :: Integer -> Integer -> Integer
myGCD a 0
  | a > 0 = a
  | a <= 0 = -a
myGCD a b = myGCD b (a `mod` b)

-- является ли дата корректной с учётом количества дней в месяце и
-- вискокосных годов?
isDateCorrectNotFeb :: Integer -> Integer -> Integer -> Bool
isDateCorrectNotFeb d m y
  | m `elem` [1, 3, 5, 8, 10, 12] = d <= 31
  | otherwise = d <= 30

isLeapYear :: Integer -> Bool
isLeapYear y
  | y `mod` 400 == 0 = True
  | y `mod` 100 == 0 = False
  | y `mod` 4 == 0 = True
  | otherwise = False

isDateCorrectFeb :: Integer -> Integer -> Integer -> Bool
isDateCorrectFeb d m y
  | isLeapYear y = d <= 29
  | otherwise = d <= 28

isDateCorrect :: Integer -> Integer -> Integer -> Bool
isDateCorrect d m y
  | m < 1 || m > 12 = False
  | d < 1 || d > 31 = False
  | m == 2 = isDateCorrectFeb d m y
  | otherwise = isDateCorrectNotFeb d m y

-- возведение числа в степень, duh
-- готовые функции и плавающую арифметику использовать нельзя
myPow :: Integer -> Integer -> Integer
myPow = notImplementedYet

-- является ли данное число простым?
isPrime :: Integer -> Bool
isPrime = notImplementedYet

type Point2D = (Double, Double)

-- рассчитайте площадь многоугольника по формуле Гаусса
-- многоугольник задан списком координат
shapeArea :: [Point2D] -> Double
-- shapeArea points = notImplementedYet
shapeArea = notImplementedYet

-- треугольник задан длиной трёх своих сторон.
-- функция должна вернуть
--  0, если он тупоугольный
--  1, если он остроугольный
--  2, если он прямоугольный
--  -1, если это не треугольник
triangleKind :: Double -> Double -> Double -> Integer
triangleKind a b c = notImplementedYet
