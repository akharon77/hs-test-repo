module Part3.Tasks where

import Util (notImplementedYet)

-- Функция finc принимает на вход функцию f и число n и возвращает список чисел [f(n), f(n + 1), ...]
finc :: (Int -> a) -> Int -> [a]
finc f n = map f [n ..]

-- Функция ff принимает на вход функцию f и элемент x и возвращает список [x, f(x), f(f(x)), f(f(f(x))) ...]
ff :: (a -> a) -> a -> [a]
ff f x = x : map f (ff f x)

-- Дан список чисел. Вернуть самую часто встречающуюся *цифру* в этих числах (если таковых несколько -- вернуть любую)
digits :: Int -> [Int]
digits 0 = []
digits x = fromInteger (y `mod` 10) : digits (fromInteger $ y `div` 10)
  where
    y = toInteger x

numFreq x = [length $ filter (== digit) digitsx | digit <- [0 .. 9]]
  where
    digitsx = digits x

sumLst :: [Int] -> [Int] -> [Int]
sumLst xs ys = map (\x -> fst x + snd x) (zip xs ys)

freqLst :: [Int] -> [Int]
freqLst [] = [0, 0, 0, 0, 0, 0, 0, 0, 0, 0]
freqLst (x : xs) = sumLst (numFreq x) (freqLst xs)

mostFreq :: [Int] -> Int
mostFreq xs = fst $ (mxFreqs !! 0)
  where
    freqs = freqLst xs
    mx = maximum freqs
    mxFreqs = filter (\x -> (snd x) == mx) (zip [0 .. 9] freqs)

-- Дан список lst. Вернуть список элементов из lst без повторений, порядок может быть произвольным.
uniq :: (Eq a) => [a] -> [a]
uniq [] = []
uniq (x : xs) = x : uniq (filter (\z -> not (z == x)) xs)

-- Функция grokBy принимает на вход список Lst и функцию F и каждому возможному
-- значению результата применения F к элементам Lst ставит в соответствие список элементов Lst,
-- приводящих к этому результату. Результат следует представить в виде списка пар.
grokBy :: (Eq k) => (a -> k) -> [a] -> [(k, [a])]
grokBy f l = zip uniq_ys xs
  where
    ys = map f l
    rev_g = zip ys l
    uniq_ys = uniq ys
    xs_by y = map snd $ filter (\p -> fst p == y) rev_g
    xs = map xs_by uniq_ys
