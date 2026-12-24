{-# LANGUAGE FlexibleInstances #-}

module Part6.Tasks where

import Data.Map
import Util (notImplementedYet)

-- Разреженное представление матрицы. Все элементы, которых нет в sparseMatrixElements, считаются нулями
data SparseMatrix a = SparseMatrix
  { sparseMatrixWidth :: Int,
    sparseMatrixHeight :: Int,
    sparseMatrixElements :: Map (Int, Int) a
  }
  deriving (Show, Eq)

-- Определите класс типов "Матрица" с необходимыми (как вам кажется) операциями,
-- которые нужны, чтобы реализовать функции, представленные ниже
class Matrix mx where
  width :: mx -> Int
  height :: mx -> Int
  get :: mx -> Int -> Int -> Int
  from :: Int -> Int -> (Int -> Int -> Int) -> mx

-- Определите экземпляры данного класса для:
--  * числа (считается матрицей 1x1)
--  * списка списков чисел
--  * типа SparseMatrix, представленного выше
instance Matrix Int where
  width _ = 1
  height _ = 1
  get mx 0 0 = mx
  from 1 1 f = f 0 0

instance Matrix [[Int]] where
  width [] = 0
  width (row : _) = length row
  height mx = length mx
  get mx i j = (mx !! i) !! j
  from w h f = [[f i j | j <- [0 .. w - 1]] | i <- [0 .. h - 1]]

instance Matrix (SparseMatrix Int) where
  width = sparseMatrixWidth
  height = sparseMatrixHeight
  get mx i j = findWithDefault 0 (i, j) (sparseMatrixElements mx)
  from w h f = SparseMatrix w h elems
    where
      elems = fromList [((i, j), val) | i <- [0 .. h - 1], j <- [0 .. w - 1], let val = f i j, val /= 0]

-- Реализуйте следующие функции
-- Единичная матрица
eye :: (Matrix m) => Int -> m
eye w = from w w f
  where
    f i j
      | i == j = 1
      | otherwise = 0

-- Матрица, заполненная нулями
zero :: (Matrix m) => Int -> Int -> m
zero w h = from w h (\_ _ -> 0)

-- Перемножение матриц
multiplyMatrix :: (Matrix m) => m -> m -> m
multiplyMatrix ma mb
  | width ma /= height mb = error "invalid sizes"
  | otherwise = from (height ma) (width mb) f
  where
    f i j = sum $ [(get ma i k) * (get mb k j) | k <- [0 .. (width ma) - 1]]

-- Определитель матрицы
minor :: (Matrix mx) => mx -> Int -> Int -> [[Int]]
minor m i j = [[get m l k | k <- [0 .. j - 1] ++ [j + 1 .. w - 1]] | l <- [0 .. i - 1] ++ [i + 1 .. h - 1]]
  where
    w = width m
    h = height m

determinant :: (Matrix m) => m -> Int
determinant m
  | w /= h = error "dimensions mismatch"
  | w == 0 = 1
  | w == 1 = get m 0 0
  | otherwise = sum [(-1) ^ c * (get m 0 c) * determinant (mminor 0 c) | c <- [0 .. w - 1]]
  where
    w = width m
    h = height m
    mminor i j = minor m i j
