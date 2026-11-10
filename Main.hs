module Main where

import Parsing
import Data.List (nub)

-- Propositional logic calculator: classifies each input line as a
-- tautology, a contradiction or a contingent proposition.


-- Data type for propositions

type Name = Char

data Prop = Const Bool -- constants (True / False)
          | Var Name -- variables
          | And Prop Prop -- conjunction
          | Or Prop Prop -- disjunction
          | Not Prop -- negation
          deriving (Show, Eq)


-- Task 1: parser
--
-- prop ::= term propCont
-- propCont ::= '|' term propCont | epsilon
-- term ::= factor termCont
-- termCont ::= '&' factor termCont | epsilon
-- factor ::= '!' factor | name | constant | '(' prop ')'
-- constant ::= 'T' | 'F'
--
-- The "Cont" rule carry an accumulator so that '&' and '|' associate
-- to the left; '&' binds tighter than '|' because 'term' sits below 'prop'.

prop :: Parser Prop
prop = do t <- term
          propCont t

propCont :: Prop -> Parser Prop
propCont acc = do char '|'
                  t <- term
                  propCont (Or acc t)
               <|> return acc

term :: Parser Prop
term = do f <- factor
          termCont f

termCont :: Prop -> Parser Prop
termCont acc = do char '&'
                  f <- factor
                  termCont (And acc f)
               <|> return acc

factor :: Parser Prop
factor = do char '!'
            f <- factor
            return (Not f)
          <|>
          do n <- name
             return (Var n)
          <|>
          do c <- constant
             return (Const c)
          <|>
          do char '('
             p <- prop
             char ')'
             return p

-- a variable is a single letter from 'a' to 'z'
name :: Parser Char
name = satisfy (\c -> c >= 'a' && c <= 'z')

-- 'T' is True and 'F' is False
constant :: Parser Bool
constant = do char 'T'
              return True
           <|>
           do char 'F'
              return False


-- Truth tables (Worksheet 5)

-- an environment gives a truth value to each variable
type Env = [(Name, Bool)]

-- variables of a proposition, without repetitions
vars :: Prop -> [Name]
vars p = nub (varsAll p)
  where
    varsAll (Const _) = []
    varsAll (Var x)   = [x]
    varsAll (Not q)   = varsAll q
    varsAll (And q r) = varsAll q ++ varsAll r
    varsAll (Or q r)  = varsAll q ++ varsAll r

-- value of a proposition in a given environment
eval :: Env -> Prop -> Bool
eval _   (Const b) = b
eval env (Var x)   = case lookup x env of
                       Just b  -> b
                       Nothing -> error "undefined variable"
eval env (Not p)   = not (eval env p)
eval env (And p q) = eval env p && eval env q
eval env (Or p q)  = eval env p || eval env q

-- all lists of n truth values (2^n lists)
booleans :: Int -> [[Bool]]
booleans 0 = [[]]
booleans n = [x : xs | x <- [False, True], xs <- booleans (n - 1)]

-- one result per row of the truth table
truthTable :: Prop -> [Bool]
truthTable p = [ eval (zip vs bs) p | bs <- booleans (length vs) ]
  where vs = vars p


-- Task 2: classification and main program

classify :: Prop -> String
classify p
  | and table = "TAUTOLOGY" -- true in every row
  | not (or table) = "CONTRADICTION" -- false in every row
  | otherwise = "CONTINGENT" -- true in some rows, false in others
  where table = truthTable p

main :: IO ()
main = do txt <- getContents
          calculator (lines txt)

-- process the input one line at a time
calculator :: [String] -> IO ()
calculator [] = return ()
calculator (l:ls)
  | null l' = calculator ls -- skip empty lines
  | otherwise = do putStrLn (evaluate l')
                   calculator ls
  where l' = filter (/= '\r') l -- tolerate Windows line endings

-- classify one line; anything that is not a full proposition is an error
evaluate :: String -> String
evaluate txt
  = case parse prop txt of
      [ (tree, "") ] -> classify tree
      _              -> "parse error; try again"