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

instance Eq (ReverseList a) where
  (==) = notImplementedYet
  (/=) = notImplementedYet

instance Semigroup (ReverseList a)

instance Monoid (ReverseList a)

instance Functor ReverseList

instance Applicative ReverseList

instance Monad ReverseList
