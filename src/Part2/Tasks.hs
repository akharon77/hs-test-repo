module Part2.Tasks where

import Util (notImplementedYet)

data BinaryOp = Plus | Minus | Times deriving (Show, Eq)

data Term
  = IntConstant {intValue :: Int} -- числовая константа
  | Variable {varName :: String} -- переменная
  | BinaryTerm {op :: BinaryOp, lhv :: Term, rhv :: Term} -- бинарная операция
  deriving (Show, Eq)

-- Для бинарных операций необходима не только реализация, но и адекватные
-- ассоциативность и приоритет
(|+|) :: Term -> Term -> Term
(|+|) x y = BinaryTerm Plus x y

infixl 7 |+|

(|-|) :: Term -> Term -> Term
(|-|) x y = BinaryTerm Minus x y

infixl 7 |-|

(|*|) :: Term -> Term -> Term
(|*|) x y = BinaryTerm Times x y

infixl 8 |*|

-- Заменить переменную `varName` на `replacement`
-- во всём выражении `expression`
replaceVar :: String -> Term -> Term -> Term
replaceVar varName replacement (Variable v)
  | v == varName = replacement
  | otherwise = Variable v
replaceVar varName replacement (BinaryTerm op lhs rhs) =
  BinaryTerm
    op
    (replaceVar varName replacement lhs)
    (replaceVar varName replacement rhs)
replaceVar varName replacement (IntConstant a) = IntConstant a

-- Посчитать значение выражения `Term`
-- если оно состоит только из констант
evaluate :: Term -> Term
evaluate (BinaryTerm Times (IntConstant 0) rhs) = IntConstant 0
evaluate (BinaryTerm Times lhs (IntConstant 0)) = IntConstant 0
evaluate (BinaryTerm op (IntConstant a) (IntConstant b))
  | op == Plus = IntConstant (a + b)
  | op == Minus = IntConstant (a - b)
  | op == Times = IntConstant (a * b)
evaluate expr@(BinaryTerm op lhs rhs)
  | evaluatedExpr == expr = expr
  | otherwise = evaluate evaluatedExpr
  where
    evaluatedExpr = BinaryTerm op (evaluate lhs) (evaluate rhs)
evaluate expr = expr
