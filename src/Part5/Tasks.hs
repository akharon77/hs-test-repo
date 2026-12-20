module Part5.Tasks where

import Util (notImplementedYet)

-- Реализуйте левую свёртку
myFoldl :: (b -> a -> b) -> b -> [a] -> b
myFoldl f x [] = x
myFoldl f x (y : ys) = myFoldl f (f x y) ys

-- Реализуйте правую свёртку
myFoldr :: (a -> b -> b) -> b -> [a] -> b
myFoldr f x [] = x
myFoldr f x (y : ys) = f y (myFoldr f x ys)

-- Используя реализации свёрток выше, реализуйте все остальные функции в данном файле

myMap :: (a -> b) -> [a] -> [b]
myMap f xs = foldr (\x ys -> f x : ys) [] xs

myConcatMap :: (a -> [b]) -> [a] -> [b]
myConcatMap f xs = foldr (\x ys -> f x ++ ys) [] xs

myConcat :: [[a]] -> [a]
myConcat xs = foldr (\x ys -> x ++ ys) [] xs

myReverse :: [a] -> [a]
myReverse = notImplementedYet

myFilter :: (a -> Bool) -> [a] -> [a]
myFilter p = notImplementedYet

myPartition :: (a -> Bool) -> [a] -> ([a], [a])
myPartition p = notImplementedYet
