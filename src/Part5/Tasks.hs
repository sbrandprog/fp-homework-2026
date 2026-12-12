module Part5.Tasks where

-- Реализуйте левую свёртку
myFoldl :: (b -> a -> b) -> b -> [a] -> b
myFoldl f res [] = res
myFoldl f res (h : t) = myFoldl f (f res h) t

-- Реализуйте правую свёртку
myFoldr :: (a -> b -> b) -> b -> [a] -> b
myFoldr f res [] = res
myFoldr f res (h : t) = f h (myFoldr f res t)

-- Используя реализации свёрток выше, реализуйте все остальные функции в данном файле

myMap :: (a -> b) -> [a] -> [b]
myMap f a = myFoldr (\h t -> f h : t) [] a

myConcatMap :: (a -> [b]) -> [a] -> [b]
myConcatMap f a = myFoldr (\h t -> f h ++ t) [] a

myConcat :: [[a]] -> [a]
myConcat a = myFoldr (++) [] a

myReverse :: [a] -> [a]
myReverse a = myFoldl (\t h -> h : t) [] a

myFilter :: (a -> Bool) -> [a] -> [a]
myFilter p a = myFoldr (\h t -> if p h then h : t else t) [] a

myPartition :: (a -> Bool) -> [a] -> ([a], [a])
myPartition p = myFoldr (\h (tTrue, tFalse) -> if p h then (h : tTrue, tFalse) else (tTrue, h : tFalse)) ([], [])
