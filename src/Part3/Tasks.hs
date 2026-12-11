module Part3.Tasks where

import Data.List (group, maximumBy, sort)
import Data.Ord (comparing)

-- Функция finc принимает на вход функцию f и число n и возвращает список чисел [f(n), f(n + 1), ...]
finc :: (Int -> a) -> Int -> [a]
finc f n = map f [n ..]

-- Функция ff принимает на вход функцию f и элемент x и возвращает список [x, f(x), f(f(x)), f(f(f(x))) ...]
ff :: (a -> a) -> a -> [a]
ff f x = x : ff f (f x)

-- Дан список чисел. Вернуть самую часто встречающуюся *цифру* в этих числах (если таковых несколько -- вернуть любую)
mostFreq :: [Int] -> Int
mostFreq = fst . maximumBy (comparing snd) . map (\g -> (minimum g, length g)) . group . sort . concatMap digits
  where
    digits n = map (\c -> fromEnum c - fromEnum '0') (show n)

-- Дан список lst. Вернуть список элементов из lst без повторений, порядок может быть произвольным.
uniq :: (Eq a) => [a] -> [a]
uniq a = uniqRec [] a
  where
    uniqRec res [] = res
    uniqRec res (h : t) = uniqRec (uniqAppend [] res h) t
    uniqAppend res [] e = e : res
    uniqAppend res (h : t) e = if h == e then (h : res) ++ t else uniqAppend (h : res) t e

-- Функция grokBy принимает на вход список Lst и функцию F и каждому возможному
-- значению результата применения F к элементам Lst ставит в соответствие список элементов Lst,
-- приводящих к этому результату. Результат следует представить в виде списка пар.
grokBy :: (Eq k) => (a -> k) -> [a] -> [(k, [a])]
grokBy f a = grokByRec [] a
  where
    grokByRec res [] = res
    grokByRec res (h : t) = grokByRec (grokByAppend [] res h) t
    grokByAppend res [] e = (f e, [e]) : res
    grokByAppend res (h : t) e = if f e == fst h then ((f e, e : snd h) : res) ++ t else grokByAppend (h : res) t e
