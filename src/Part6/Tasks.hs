{-# LANGUAGE FlexibleInstances #-}

module Part6.Tasks where

import Data.List (permutations)
import qualified Data.Map as Map

-- Разреженное представление матрицы. Все элементы, которых нет в sparseMatrixElements, считаются нулями
data SparseMatrix a = SparseMatrix
  { sparseMatrixWidth :: Int,
    sparseMatrixHeight :: Int,
    sparseMatrixElements :: Map.Map (Int, Int) a
  }
  deriving (Show, Eq)

-- Определите класс типов "Матрица" с необходимыми (как вам кажется) операциями,
-- которые нужны, чтобы реализовать функции, представленные ниже
class Matrix mx where
  matEye :: Int -> mx
  matZero :: Int -> Int -> mx
  matWidth :: mx -> Int
  matHeight :: mx -> Int
  matMul :: mx -> mx -> mx
  matDet :: mx -> Int

inverseCount :: [Int] -> Int
inverseCount [] = 0
inverseCount (h : t) = (length (Prelude.filter (< h) t)) + inverseCount t

-- Определите экземпляры данного класса для:
--  * числа (считается матрицей 1x1)
--  * списка списков чисел
--  * типа SparseMatrix, представленного выше
instance Matrix Int where
  matEye w = 1
  matZero w h = 0
  matWidth m = 1
  matHeight m = 1
  matMul a b = a * b
  matDet m = m

instance Matrix [[Int]] where
  matEye w = [[if c == r then 1 else 0 | c <- [0 .. w - 1]] | r <- [0 .. w - 1]]
  matZero w h = [[0 | c <- [0 .. w - 1]] | r <- [0 .. h - 1]]
  matWidth [] = 0
  matWidth (r : rs) = length r
  matHeight m = length m
  matMul a b = [[sum [(a !! r !! k) * (b !! k !! c) | k <- [0 .. min (matWidth a) (matHeight b) - 1]] | c <- [0 .. matWidth b - 1]] | r <- [0 .. matHeight a - 1]]
  matDet m = sum ([(-1) ^ inverseCount (p) * product [(m !! i !! (p !! i)) | i <- [0 .. n - 1]] | p <- permutations [0 .. n - 1]])
    where
      n = min (matWidth m) (matHeight m)

instance Matrix (SparseMatrix Int) where
  matEye w = SparseMatrix w w (Map.fromList [((c, c), 1) | c <- [0 .. w - 1]])
  matZero w h = SparseMatrix w h Map.empty
  matWidth m = sparseMatrixWidth m
  matHeight m = sparseMatrixHeight m
  matMul a b = SparseMatrix (matWidth b) (matHeight a) (Map.filter (/= 0) (Map.fromList [((r, c), sum [(elem a r k) * (elem b k c) | k <- [0 .. min (matWidth a) (matHeight b) - 1]]) | c <- [0 .. matWidth b - 1], r <- [0 .. matHeight a - 1]]))
    where
      elem m r c = Map.findWithDefault 0 (r, c) (sparseMatrixElements m)
  matDet m = sum ([(-1) ^ inverseCount (p) * product [(elem m i (p !! i)) | i <- [0 .. n - 1]] | p <- permutations [0 .. n - 1]])
    where
      n = min (matWidth m) (matHeight m)
      elem m r c = Map.findWithDefault 0 (r, c) (sparseMatrixElements m)

-- Реализуйте следующие функции
-- Единичная матрица
eye :: (Matrix m) => Int -> m
eye w = matEye w

-- Матрица, заполненная нулями
zero :: (Matrix m) => Int -> Int -> m
zero w h = matZero w h

-- Перемножение матриц
multiplyMatrix :: (Matrix m) => m -> m -> m
multiplyMatrix a b = matMul a b

-- Определитель матрицы
determinant :: (Matrix m) => m -> Int
determinant m = matDet m
