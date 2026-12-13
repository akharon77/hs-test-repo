module Part1.Tasks where

import Util (notImplementedYet)

-- синус числа (формула Тейлора)
myFac :: Double -> Double
myFac 0 = 1
myFac n = n * myFac (n - 1)

invFakLst :: [Double]
invFakLst = map (\x -> 1 / myFac x) [0 ..]

sinSignLst :: [Double]
sinSignLst = 0 : 1 : 0 : -1 : sinSignLst

sinCoeffLst :: [Double]
sinCoeffLst = zipWith (*) sinSignLst invFakLst

powersLst :: Double -> [Double]
powersLst x = iterate (x *) 1

normArg :: Double -> Double
normArg x
  | y < -pi = y + 2 * pi
  | y > pi = y - 2 * pi
  | otherwise = y
  where
    y = x - fromIntegral (floor (x / (2 * pi))) * 2 * pi

trigHelper :: [Double] -> Double -> Double
trigHelper l x = sum $ take 42 $ zipWith (*) l (powersLst x)

sinHelper :: Double -> Double
sinHelper = trigHelper sinCoeffLst

mySin :: Double -> Double
mySin x
  | y < 0 = -mySin (-y)
  | y > pi / 2 = mySin (pi - y)
  | otherwise = sinHelper y
  where
    y = normArg x

-- косинус числа (формула Тейлора)
cosSignLst :: [Double]
cosSignLst = 1 : 0 : -1 : 0 : cosSignLst

cosCoeffLst :: [Double]
cosCoeffLst = zipWith (*) cosSignLst invFakLst

cosHelper :: Double -> Double
cosHelper = trigHelper cosCoeffLst

myCos :: Double -> Double
myCos x
  | y < 0 = myCos (-y)
  | y > pi / 2 = -myCos (pi - y)
  | otherwise = cosHelper y
  where
    y = normArg x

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
myPow a 0 = 1
myPow a n = a * myPow a (n - 1)

-- является ли данное число простым?
isPrime :: Integer -> Bool
isPrime n = all (\x -> not (x == 0)) (map (\x -> n `mod` x) [2 .. n - 1])

type Point2D = (Double, Double)

-- рассчитайте площадь многоугольника по формуле Гаусса
-- многоугольник задан списком координат
shapeHelperMul :: [(Double, Double)] -> [Double]
shapeHelperMul = map (\x -> (fst x * snd x))

shapeHelper1 :: [(a, b)] -> [(a, b)]
shapeHelper1 points@(y : ys) = zip (map fst points) (map snd ys)

shapeSum1 :: [(Double, Double)] -> Double
shapeSum1 points = sum $ shapeHelperMul $ shapeHelper1 points

shapeHelper2 :: [(b1, b2)] -> [(b2, b1)]
shapeHelper2 points@(y : ys) = zip (map snd points) (map fst ys)

shapeSum2 :: [(Double, Double)] -> Double
shapeSum2 points = sum $ shapeHelperMul $ shapeHelper2 points

shapeArea :: [Point2D] -> Double
shapeArea points@(y : ys) = 0.5 * abs (shapeSum1 cyclicPoints - shapeSum2 cyclicPoints)
  where
    cyclicPoints = points ++ [y]

-- треугольник задан длиной трёх своих сторон.
-- функция должна вернуть
--  0, если он тупоугольный
--  1, если он остроугольный
--  2, если он прямоугольный
--  -1, если это не треугольник
triangleKind :: Double -> Double -> Double -> Integer
triangleKind a b c
  | sa + sb < sc = -1
  | abs (sq) < 1e-6 = 2
  | sq > 0 = 1
  | otherwise = 0
  where
    sa = minimum [a, b, c]
    sc = maximum [a, b, c]
    sb = a + b + c - sa - sc
    sq = sa * sa + sb * sb - sc * sc
