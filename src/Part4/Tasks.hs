module Part4.Tasks where

import Util (notImplementedYet)

-- Перевёрнутый связный список -- хранит ссылку не на последующию, а на предыдущую ячейку
data ReverseList a = REmpty | (ReverseList a) :< a

infixl 5 :<

-- Функция-пример, делает из перевёрнутого списка обычный список
-- Использовать rlistToList в реализации классов запрещено =)
rlistToList :: ReverseList a -> [a]
rlistToList lst =
  reverse (reversed lst)
  where
    reversed REmpty = []
    reversed (init :< last) = last : reversed init

-- Реализуйте обратное преобразование
listToRlist :: [a] -> ReverseList a
listToRlist [] = REmpty
listToRlist lst = listToRlist (reverse xs) :< x
  where
    revLst@(x : xs) = reverse lst

-- Реализуйте все представленные ниже классы (см. тесты)
instance (Show a) => Show (ReverseList a) where
  showsPrec _ REmpty = showString "[]"
  showsPrec _ lst = showString "[" . showsElements lst . showString "]"
    where
      showsElements REmpty = shows ""
      showsElements (REmpty :< x) = showsPrec 0 x
      showsElements (xs :< x) =
        showsElements xs . showString "," . showsPrec 0 x
  show x = showsPrec 0 x ""

instance (Eq a) => Eq (ReverseList a) where
  (==) REmpty REmpty = True
  (==) REmpty _ = False
  (==) _ REmpty = False
  (==) (xs :< x) (ys :< y)
    | x == y = xs == ys
    | otherwise = False

  (/=) REmpty REmpty = False
  (/=) REmpty _ = True
  (/=) _ REmpty = True
  (/=) (xs :< x) (ys :< y)
    | x /= y = xs /= ys
    | otherwise = True

instance Semigroup (ReverseList a) where
  xs <> REmpty = xs
  xs <> (ys :< y) = (xs <> ys) :< y

instance Monoid (ReverseList a) where
  mempty = REmpty

instance Functor ReverseList where
  fmap f REmpty = REmpty
  fmap f (xs :< x) = (fmap f xs) :< f x

instance Applicative ReverseList where
  pure x = (REmpty :< x)
  REmpty <*> xs = REmpty
  (fs :< f) <*> xs = (fs <*> xs) <> fmap f xs

instance Monad ReverseList where
  REmpty >>= f = REmpty
  (xs :< x) >>= f = (xs >>= f) <> f x
