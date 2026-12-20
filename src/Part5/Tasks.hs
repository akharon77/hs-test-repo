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
myReverse xs = foldl (\ys x -> x : ys) [] xs

myFilter :: (a -> Bool) -> [a] -> [a]
myFilter p xs = foldr f [] xs
  where
    f x ys
      | p x = x : ys
      | otherwise = ys

myPartition :: (a -> Bool) -> [a] -> ([a], [a])
myPartition p xs = foldr f ([], []) xs
  where
    f x (ys1, ys2)
      | p x = (x : ys1, ys2)
      | otherwise = (ys1, x : ys2)
