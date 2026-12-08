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
(|+|) left right = BinaryTerm Plus left right

infixl 6 |+|

(|-|) :: Term -> Term -> Term
(|-|) left right = BinaryTerm Minus left right

infixl 6 |-|

(|*|) :: Term -> Term -> Term
(|*|) left right = BinaryTerm Times left right

infixl 7 |*|

-- Заменить переменную `varName` на `replacement`
-- во всём выражении `expression`
replaceVar :: String -> Term -> Term -> Term
replaceVar varName replacement expression = case expression of
  IntConstant _ -> expression
  Variable name -> if varName == name then replacement else expression
  BinaryTerm op left right -> BinaryTerm op (replaceVar varName replacement left) (replaceVar varName replacement right)

-- Посчитать значение выражения `Term`
-- если оно состоит только из констант
evaluate :: Term -> Term
evaluate expression = case expression of
  IntConstant _ -> expression
  Variable _ -> expression
  BinaryTerm op left right -> case op of
    Plus -> applyOp op (+) (evaluate left) (evaluate right)
    Minus -> applyOp op (-) (evaluate left) (evaluate right)
    Times -> applyOp op (*) (evaluate left) (evaluate right)
    where
      applyOp op fun (IntConstant left) (IntConstant right) = IntConstant (fun left right)
      applyOp op fun left right = BinaryTerm op left right
