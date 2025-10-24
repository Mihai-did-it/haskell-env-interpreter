{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE FlexibleInstances #-}

{- | CSE114A: Programming Assignment 3

     See the README for instructions.
 -}

module Hw3 where

import Prelude hiding (lookup)

-- | The `Expr` data type represents simple arithmetic expressions.
data Expr = PlusE Expr Expr
          | MinusE Expr Expr
          | TimesE Expr Expr
          | NumE Int



-- | `simpleEval` takes an expr `e`, evaluates it, and returns its value as an `Int`.
--
-- >>> simpleEval (NumE 8)
-- 8
--
-- >>> simpleEval (PlusE (NumE 3) (MinusE (NumE 2) (NumE 1)))
-- 4
--
-- >>> simpleEval (TimesE (TimesE (NumE 4) (NumE 6)) (PlusE (NumE 1) (NumE 2)))
-- 72
--
-- >>> simpleEval (MinusE (NumE (-3)) (PlusE (NumE 1) (NumE 2)))
-- -6




simpleEval :: Expr -> Int
simpleEval expression = 
    case expression of
        NumE num -> num
        PlusE expr1 expr2 -> 
            let val1 = simpleEval expr1
                val2 = simpleEval expr2
            in
                val1 + val2
        MinusE ex1 ex2 -> 
            let result1 = simpleEval ex1
                result2 = simpleEval ex2
            in
                result1 - result2
        TimesE left right -> 
            let leftVal = simpleEval left
                rightVal = simpleEval right
            in
                leftVal * rightVal





-- | `opMaybe` takes a binary operation `op` of type `Int -> Int -> Int`
--   and two expressions `m1` and `m2` of type `Maybe Int`.
--   If either (or both) of `m1` and `m2` is `Nothing`, then `opMaybe`
--   returns `Nothing`.  Otherwise, `m1` and `m2` are both `Int`s with
--   `Just` wrappers around them, and `opMaybe` returns the result of
--   combining those `Int` values using `op`, but wrapped in the `Just`
--   constructor.
--
-- >>> opMaybe (+) (Just 3) (Just 5)
-- Just 8
--
-- >>> opMaybe (-) (Just 3) (Just 5)
-- Just (-2)
--
-- >>> opMaybe (*) (Just 3) (Just 5)
-- Just 15
--
-- >>> opMaybe (+) (Just 3) Nothing
-- Nothing
--
-- >>> opMaybe (-) Nothing (Just 3)
-- Nothing
--
-- >>> opMaybe (*) Nothing Nothing
-- Nothing
--
-- >>> opMaybe (\x y -> x + y + 5) (Just 3) (Just 2)
-- Just 10
--
-- >>> opMaybe (\x y -> x + y + 5) Nothing (Just 2)
-- Nothing





opMaybe :: (Int -> Int -> Int) -> Maybe Int -> Maybe Int -> Maybe Int
opMaybe op (Just x) (Just y) = Just (op x y)
opMaybe _ _ _ = Nothing



data VarExpr = PlusVE VarExpr VarExpr
             | MinusVE VarExpr VarExpr
             | TimesVE VarExpr VarExpr
             | NumVE Int
             | Var String

type ListEnv = [(String, Int)]



lookupVar :: String -> ListEnv -> Maybe Int
lookupVar _ [] = Nothing
lookupVar s ((k, v) : rest)
  | s == k    = Just v
  | otherwise = lookupVar s rest




-- | `varExprListEval` takes an expression `e` of type `VarExpr`
--   and an environment `env` of type `ListEnv`
--   and evaluates `e` given `env`.
--   If `e` contains variables not bound in `env`,
--   `varExprListEval` returns `Nothing`.
--   Otherwise, `varExprListEval` returns the value of `e`, wrapped in `Just`.
--
-- >>> varExprListEval [("x", 3)] (Var "x")
-- Just 3
--
-- >>> varExprListEval [("x", 4), ("y", 7)] (PlusVE (Var "x") (MinusVE (NumVE 2) (Var "y")))
-- Just (-1)
--
-- >>> varExprListEval [("x", 4), ("y", 7)] (TimesVE (Var "z") (NumVE 3))
-- Nothing
--
-- >>> varExprListEval [] (TimesVE (Var "x") (NumVE 3))
-- Nothing
--
-- >>> varExprListEval [] (TimesVE (NumVE 7) (NumVE 3))
-- Just 21

varExprListEval :: ListEnv -> VarExpr -> Maybe Int
varExprListEval listEnv expr = 
    case expr of
        NumVE number -> Just number
        Var varName -> lookupVar varName listEnv
        PlusVE leftExpr rightExpr -> 
            let result1 = varExprListEval listEnv leftExpr
                result2 = varExprListEval listEnv rightExpr
            in
                if result1 == Nothing then Nothing
                else if result2 == Nothing then Nothing
                else opMaybe (+) result1 result2
        MinusVE expr1 expr2 -> 
            let evalExpr1 = varExprListEval listEnv expr1
                evalExpr2 = varExprListEval listEnv expr2
            in
                if evalExpr1 == Nothing then Nothing
                else if evalExpr2 == Nothing then Nothing
                else opMaybe (-) evalExpr1 evalExpr2
        TimesVE part1 part2 -> 
            let resLeft = varExprListEval listEnv part1
                resRight = varExprListEval listEnv part2
            in
                if resLeft == Nothing then Nothing
                else if resRight == Nothing then Nothing
                else opMaybe (*) resLeft resRight



type FunEnv = String -> Maybe Int




-- | `varExprFunEval` takes an expression `e` of type `VarExpr`
--   and an environment `env` of type `FunEnv`
--   and evaluates `e` given `env`.
--   If `e` contains variables not bound in `env`,
--   `varExprFunEval` returns `Nothing`.
--   Otherwise, `varExprFunEval` returns the value of `e`, wrapped in `Just`.
--
-- >>> varExprFunEval (\v -> if v == "x" then Just 3 else Nothing) (Var "x")
-- Just 3
--
-- >>> varExprFunEval (\v -> if v == "x" then Just 4 else (if v == "y" then Just 7 else Nothing)) (PlusVE (Var "x") (MinusVE (NumVE 2) (Var "y")))
-- Just (-1)
--
-- >>> varExprFunEval (\v -> if v == "x" then Just 4 else (if v == "y" then Just 7 else Nothing)) (TimesVE (Var "z") (NumVE 3))
-- Nothing
--
-- >>> varExprFunEval (\v -> Nothing) (TimesVE (Var "x") (NumVE 3))
-- Nothing
--
-- >>> varExprFunEval (\v -> Nothing) (TimesVE (NumVE 7) (NumVE 3))
-- Just 21




varExprFunEval :: FunEnv -> VarExpr -> Maybe Int
varExprFunEval funcEnv expression = 
    case expression of
        NumVE num -> Just num
        Var varName -> funcEnv varName
        PlusVE exprA exprB -> 
            let evalA = varExprFunEval funcEnv exprA
                evalB = varExprFunEval funcEnv exprB
            in
                if evalA == Nothing then Nothing
                else if evalB == Nothing then Nothing
                else opMaybe (+) evalA evalB
        MinusVE ex1 ex2 -> 
            let firstEval = varExprFunEval funcEnv ex1
                secondEval = varExprFunEval funcEnv ex2
            in
                if firstEval == Nothing then Nothing
                else if secondEval == Nothing then Nothing
                else opMaybe (-) firstEval secondEval
        TimesVE elem1 elem2 -> 
            let evalLeft = varExprFunEval funcEnv elem1
                evalRight = varExprFunEval funcEnv elem2
            in
                if evalLeft == Nothing then Nothing
                else if evalRight == Nothing then Nothing
                else opMaybe (*) evalLeft evalRight


-- | `show` takes a `VarExpr` and returns a printable string representation of it.
--
-- >>> show (NumVE 8)
-- "8"
-- 
-- >>> show (TimesVE (NumVE 7) (NumVE 3))
-- "(7 * 3)"
-- 
-- >>> show (PlusVE (NumVE 3) (MinusVE (NumVE 2) (NumVE 1)))
-- "(3 + (2 - 1))"
-- 
-- >>> show (TimesVE (TimesVE (NumE 4) (NumVE 6)) (PlusVE (NumVE 1) (NumVE 2)))
-- "((4 * 6) * (1 + 2))"
--
-- >>> show (Var "x")
-- "x"
--
-- >>> show (TimesVE (Var "x") (PlusVE (NumVE 1) (Var "y")))
-- "(x * (1 + y))"

instance Show VarExpr where
  show :: VarExpr -> String
  show (NumVE n) = show n
  show (Var s) = s
  show (PlusVE e1 e2) = "(" ++ show e1 ++ " + " ++ show e2 ++ ")"
  show (MinusVE e1 e2) = "(" ++ show e1 ++ " - " ++ show e2 ++ ")"
  show (TimesVE e1 e2) = "(" ++ show e1 ++ " * " ++ show e2 ++ ")"





-- | `(==)` takes two `VarExpr`s and compares them for equality,
--   returning `True` if they are equal and `False` otherwise.
--   `VarExpr`s are considered equal if they evaluate to the same value.
--
-- >>> (TimesVE (NumVE 7) (NumVE 3)) == (TimesVE (NumVE 3) (NumVE 7))
-- True
-- >>> (TimesVE (NumVE 7) (NumVE 3)) == (TimesVE (NumVE 6) (NumVE 7))
-- False
-- >>> NumVE 2 == NumVE 3
-- False
-- >>> Var "x" == Var "x"
-- True
-- >>> Var "y" == Var "x"
-- True
-- >>> (TimesVE (NumVE 7) (NumVE 3)) == (TimesVE (NumVE 7) (Var "x")))
-- False



instance Eq VarExpr where
    (==) :: VarExpr -> VarExpr -> Bool
    exprOne == exprTwo = 
        let evalOne = varExprEval (emptyEnv :: ListEnv) exprOne
            evalTwo = varExprEval (emptyEnv :: ListEnv) exprTwo
        in
            case (evalOne, evalTwo) of
                (Just n1, Just n2) -> n1 == n2
                (Nothing, Nothing) -> True
                _ -> False

-- | A type class for environments
--
-- >>> lookupInEnv "x" (extendEnv "x" 3 (emptyEnv :: ListEnv))
-- Just 3
--
-- >>> lookupInEnv "y" (extendEnv "x" 3 (emptyEnv :: ListEnv))
-- Nothing
--
-- >>> lookupInEnv "y" (extendEnv "x" 3 (extendEnv "y" 4 (emptyEnv :: ListEnv)))
-- Just 4
--
-- >>> lookupInEnv "x" (extendEnv "x" 3 (emptyEnv :: FunEnv))
-- Just 3
--
-- >>> lookupInEnv "y" (extendEnv "x" 3 (emptyEnv :: FunEnv))
-- Nothing
--
-- >>> lookupInEnv "y" (extendEnv "x" 3 (extendEnv "y" 4 (emptyEnv :: FunEnv)))
-- Just 4





class Env a where
    emptyEnv :: a
    lookupInEnv :: String -> a -> Maybe Int
    extendEnv :: String -> Int -> a -> a

instance Env ListEnv where
    emptyEnv :: ListEnv
    emptyEnv = []

    lookupInEnv :: String -> ListEnv -> Maybe Int
    lookupInEnv key environment = 
        lookupVar key environment

    extendEnv :: String -> Int -> ListEnv -> ListEnv
    extendEnv variable value environment = 
        (variable, value) : environment

instance Env FunEnv where
    emptyEnv :: FunEnv
    emptyEnv = \_ -> Nothing

    lookupInEnv :: String -> FunEnv -> Maybe Int
    lookupInEnv key environment = environment key

    extendEnv :: String -> Int -> FunEnv -> FunEnv
    extendEnv variable value environment = 
        \name -> if name == variable then Just value 
                 else environment name





-- | `varExprEval` takes an expression `e` of type `VarExpr`
--   and an environment `env` that implements the `Env` type class,
--   and evaluates `e` given `env`.
--   If `e` contains variables not bound in `env`,
--   `varExprFunEval` returns `Nothing`.
--   Otherwise, `varExprFunEval` returns the value of `e`, wrapped in `Just`.
--
-- >>> varExprEval (extendEnv "x" 3 (emptyEnv :: ListEnv)) (Var "x")
-- Just 3
--
-- >>> varExprEval (extendEnv "x" 3 (extendEnv "y" 7 (emptyEnv :: ListEnv))) (PlusVE (Var "x") (MinusVE (NumVE 2) (Var "y")))
-- Just (-3)
--
-- >>> varExprEval (extendEnv "x" 3 (extendEnv "y" 7 (emptyEnv :: ListEnv))) (TimesVE (Var "z") (NumVE 3))
-- Nothing
--
-- >>> varExprEval (emptyEnv :: ListEnv) (TimesVE (Var "x") (NumVE 3))
-- Nothing
--
-- >>> varExprEval (emptyEnv :: ListEnv) (TimesVE (NumVE 7) (NumVE 3))
-- Just 21
--
-- >>> varExprEval (extendEnv "x" 3 (emptyEnv :: FunEnv)) (Var "x")
-- Just 3
--
-- >>> varExprEval (extendEnv "x" 3 (extendEnv "y" 7 (emptyEnv :: FunEnv))) (PlusVE (Var "x") (MinusVE (NumVE 2) (Var "y")))
-- Just (-3)
--
-- >>> varExprEval (extendEnv "x" 3 (extendEnv "y" 7 (emptyEnv :: FunEnv))) (TimesVE (Var "z") (NumVE 3))
-- Nothing
--
-- >>> varExprEval (emptyEnv :: FunEnv) (TimesVE (Var "x") (NumVE 3))
-- Nothing
--
-- >>> varExprEval (emptyEnv :: FunEnv) (TimesVE (NumVE 7) (NumVE 3))
-- Just 21

varExprEval :: Env a => a -> VarExpr -> Maybe Int
varExprEval env expression = 
    case expression of
        NumVE number -> Just number
        Var variable -> lookupInEnv variable env
        PlusVE expr1 expr2 -> 
            let
                eval1 = varExprEval env expr1
                eval2 = varExprEval env expr2
            in
                if eval1 == Nothing then Nothing
                else if eval2 == Nothing then Nothing
                else opMaybe (+) eval1 eval2
        MinusVE exp1 exp2 -> 
            let
                firstResult = varExprEval env exp1
                secondResult = varExprEval env exp2
            in
                if firstResult == Nothing then Nothing
                else if secondResult == Nothing then Nothing
                else opMaybe (-) firstResult secondResult
        TimesVE elem1 elem2 -> 
            let
                left = varExprEval env elem1
                right = varExprEval env elem2
            in
                if left == Nothing then Nothing
                else if right == Nothing then Nothing
                else opMaybe (*) left right



-- | `evalAll` takes a list of `VarExpr`s and an environment,
--   and evaluates each VarExpr using the provided environment,
--   resulting in a list of `Maybe Int` values.
--
-- >>> evalAll (emptyEnv :: ListEnv) [NumVE 30, NumVE 40, NumVE 20]
-- [Just 30, Just 40, Just 20]
--
-- >>> evalAll (emptyEnv :: ListEnv) [TimesVE (Var "z") (NumVE 3), TimesVE (NumVE 0) (NumVE 3)]
-- [Nothing, Just 0]
--
-- >>> evalAll (extendEnv "z" 3 (emptyEnv :: ListEnv)) [NumVE 0, MinusVE (NumVE 2) (NumVE 1), TimesVE (Var "z") (NumVE 3)]
-- [Just 0, Just 1, Just 9]
--
-- >>> evalAll (emptyEnv :: ListEnv) [TimesVE (NumVE 7) (NumVE 3), TimesVE (NumVE 3) (NumVE 7)]
-- [Just 21, Just 21]
--
-- >>> evalAll (extendEnv "z" 3 (emptyEnv :: ListEnv)) [Var "z", TimesVE (Var "z") (Var "z"), NumVE 1]
-- [Just 3, Just 9, Just 1]
--
-- >>> evalAll (extendEnv "z" 3 (emptyEnv :: ListEnv)) [NumVE 1, Var "x", Var "z"]
-- [Just 1, Nothing, Just 3]]
--
-- >>> evalAll (emptyEnv :: FunEnv) [NumVE 30, NumVE 40, NumVE 20]
-- [Just 30, Just 40, Just 20]
--
-- >>> evalAll (emptyEnv :: FunEnv) [TimesVE (Var "z") (NumVE 3), TimesVE (NumVE 0) (NumVE 3)]
-- [Nothing, Just 0]
--
-- >>> evalAll (extendEnv "z" 3 (emptyEnv :: FunEnv)) [NumVE 0, MinusVE (NumVE 2) (NumVE 1), TimesVE (Var "z") (NumVE 3)]
-- [Just 0, Just 1, Just 9]
--
-- >>> evalAll (emptyEnv :: FunEnv) [TimesVE (NumVE 7) (NumVE 3), TimesVE (NumVE 3) (NumVE 7)]
-- [Just 21, Just 21]
--
-- >>> evalAll (extendEnv "z" 3 (emptyEnv :: FunEnv)) [Var "z", TimesVE (Var "z") (Var "z"), NumVE 1]
-- [Just 3, Just 9, Just 1]
--
-- >>> evalAll (extendEnv "z" 3 (emptyEnv :: FunEnv)) [NumVE 1, Var "x", Var "z"]
-- [Just 1, Nothing, Just 3]]




evalAll :: Env a => a -> [VarExpr] -> [Maybe Int]
evalAll env expressions = 
    let 
        evaluator expr = 
            let result = varExprEval env expr
            in
                if result == Nothing then Nothing
                else result
    in
        map evaluator expressions






-- | `sumEval` takes a list of `VarExpr`s and an environment,
--   evaluates each `VarExpr` using the provided environment,
--   and sums their values, resulting in a single `Maybe Int` value.
--   If *any* of the provided `VarExpr`s evaluate to `Nothing`,
--   then sumEval should return `Nothing`;
--   otherwise, it should return the sum of the `Int`s they evaluate to,
--   wrapped in the `Just` constructor.
--
-- >>> sumEval (emptyEnv :: ListEnv) [NumVE 30, NumVE 40, NumVE 20]
-- Just 90
--
-- >>> sumEval (emptyEnv :: ListEnv) [TimesVE (Var "z") (NumVE 3), TimesVE (NumVE 0) (NumVE 3)]
-- Nothing
--
-- >>> sumEval (extendEnv "z" 3 (emptyEnv :: ListEnv)) [NumVE 0, MinusVE (NumVE 2) (NumVE 1), TimesVE (Var "z") (NumVE 3)]
-- Just 10
--
-- >>> sumEval (emptyEnv :: ListEnv) [TimesVE (NumVE 7) (NumVE 3), TimesVE (NumVE 3) (NumVE 7)]
-- Just 42
--
-- >>> sumEval (extendEnv "z" 3 (emptyEnv :: ListEnv)) [Var "z", TimesVE (Var "z") (Var "z"), NumVE 1]
-- Just 13
--
-- >>> sumEval (extendEnv "z" 3 (emptyEnv :: ListEnv)) [NumVE 1, Var "x", Var "z"]
-- Nothing
--
-- >>> sumEval (emptyEnv :: FunEnv) [NumVE 30, NumVE 40, NumVE 20]
-- Just 90
--
-- >>> sumEval (emptyEnv :: FunEnv) [TimesVE (Var "z") (NumVE 3), TimesVE (NumVE 0) (NumVE 3)]
-- Nothing
--
-- >>> sumEval (extendEnv "z" 3 (emptyEnv :: FunEnv)) [NumVE 0, MinusVE (NumVE 2) (NumVE 1), TimesVE (Var "z") (NumVE 3)]
-- Just 10
--
-- >>> sumEval (emptyEnv :: FunEnv) [TimesVE (NumVE 7) (NumVE 3), TimesVE (NumVE 3) (NumVE 7)]
-- Just 42
--
-- >>> sumEval (extendEnv "z" 3 (emptyEnv :: FunEnv)) [Var "z", TimesVE (Var "z") (Var "z"), NumVE 1]
-- Just 13
--
-- >>> sumEval (extendEnv "z" 3 (emptyEnv :: FunEnv)) [NumVE 1, Var "x", Var "z"]
-- Nothing



sumEval :: Env a => a -> [VarExpr] -> Maybe Int
sumEval env exprList = 
    let
        folder elem acc = 
            let result = varExprEval env elem
            in
                if result == Nothing then Nothing
                else 
                    if acc == Nothing then Nothing
                    else opMaybe (+) result acc
    in
        foldr folder (Just 0) exprList

