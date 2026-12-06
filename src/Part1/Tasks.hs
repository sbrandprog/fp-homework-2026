module Part1.Tasks where

import Data.List (sort)

reduceAngle :: Double -> Double
reduceAngle x = x - n * twoPi
  where
    twoPi = 2 * pi
    n = fromIntegral (round (x / twoPi) :: Integer)

trignomSeries res sign acc x fact_i 0 = res
trignomSeries res sign acc x fact_i n = trignomSeries (res + sign * acc') (-1 * sign) acc' x (fact_i + 2) (n - 1)
  where
    acc' = (acc * x * x) / ((fact_i + 1) * (fact_i + 2))

-- синус числа (формула Тейлора)
mySin :: Double -> Double
mySin x = trignomSeries x' (-1) x' x' 1 7
  where
    x' = reduceAngle x

-- косинус числа (формула Тейлора)
myCos :: Double -> Double
myCos x = trignomSeries 1 (-1) 1 x' 0 7
  where
    x' = reduceAngle x

-- наибольший общий делитель двух чисел
myGCD :: Integer -> Integer -> Integer
myGCD a b = myGCDRec (abs a) (abs b)

myGCDRec x y
  | y == 0 = x
  | otherwise = myGCDRec y (x `rem` y)

-- является ли дата корректной с учётом количества дней в месяце и
-- вискокосных годов?
isDateCorrect :: Integer -> Integer -> Integer -> Bool
isDateCorrect day month year =
  month >= 1 && month <= 12 && day >= 1 && day <= daysInMonth month year
  where
    isLeap y =
      y `rem` 4 == 0 && (y `rem` 100 /= 0 || y `rem` 400 == 0)
    daysInMonth m y
      | m `elem` [4, 6, 9, 11] = 30
      | m == 2 = if isLeap y then 29 else 28
      | otherwise = 31

-- возведение числа в степень, duh
-- готовые функции и плавающую арифметику использовать нельзя
myPow :: Integer -> Integer -> Integer
myPow x e = myPowRec 1 x e

myPowRec res x e
  | e < 0 = 0
  | e == 0 = res
  | otherwise = myPowRec (res * x) x (e - 1)

-- является ли данное число простым?
isPrime :: Integer -> Bool
isPrime n
  | n < 2 = False
  | n == 2 = True
  | n `rem` 2 == 0 = False
  | otherwise = isPrimeRec n 3

isPrimeRec n i
  | i >= n = True
  | n `rem` i == 0 = False
  | otherwise = isPrimeRec n (i + 2)

type Point2D = (Double, Double)

-- рассчитайте площадь многоугольника по формуле Гаусса
-- многоугольник задан списком координат
shapeArea :: [Point2D] -> Double
shapeArea points = abs (sum (zipWith cross points pointsShifted)) / 2
  where
    pointsShifted = (drop 1 points ++ take 1 points)
    cross (x1, y1) (x2, y2) = x1 * y2 - x2 * y1

-- треугольник задан длиной трёх своих сторон.
-- функция должна вернуть
--  0, если он тупоугольный
--  1, если он остроугольный
--  2, если он прямоугольный
--  -1, если это не треугольник
triangleKind :: Double -> Double -> Double -> Integer
triangleKind a b c
  | a <= 0 || b <= 0 || c <= 0 = -1
  | x + y <= z = -1
  | abs diff < 1e-6 = 2
  | diff > 0 = 0
  | otherwise = 1
  where
    [x, y, z] = sort [a, b, c]
    diff = z * z - x * x - y * y
