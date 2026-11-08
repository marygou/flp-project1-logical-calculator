{- Organização do projeto por etapas (cada uma pode ser testada no ghci antes de passar à seguinte):
    Etapa 0: o tipo Prop
    Etapa 1: o parser (TASK 1)
    Etapa 2: avaliar, variáveis, atribuições, tabela de verdade (Ficha 5)
    Etapa 3: classify (TASK 2)
    Etapa 4: main (TASK 2)
-}
module Main where

import Parsing
import Data.Char
import Data.List (nub)

-- main temporario -> fazer na etapa 4
main :: IO ()
main = return ()

-- Etapa 0: tipo de dados para proposições (aula 10)
data Prop = Const Bool      -- constantes (True / False)
          | Var Char        -- variáveis
          | And Prop Prop   -- conjunção
          | Or Prop Prop    -- disjunção
          | Not Prop        -- negação
          deriving (Show, Eq)  -- Eq é útil para comparar resultados nos testes


-- Etapa 1: parser para proposições (TASK 1)
 
-- | Gramática (| = disjunção, & = conjunção, ! = negação):
--
-- prop ::= term propCont
-- propCont ::= '|' term propCont | epsilon
--
-- term ::= factor termCont
-- termCont ::= '&' factor termCont | epsilon
--
-- factor ::= '!' factor | name | constant | '(' prop ')'
-- constant ::= 'T' | 'F'
--
-- Tal como na Calculator.hs do material da cadeira, cada regra "Cont" recebe um acumulador
-- isto faz com que & e | associem à esquerda (a&b&c = (a&b)&c) e que & tenha maior precedência do que |.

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
 
-- | nome de variável: uma única letra minúscula
name :: Parser Char
name = satisfy isLower
 
-- | constante booleana: T ou F
constant :: Parser Bool
constant = do char 'T'
              return True
           <|>
           do char 'F'
              return False
 
-- Testes feitos:
--   parse prop "a&b" deu  [(And (Var 'a') (Var 'b'), "")]
--   parse prop "a&b&c" deu  [(And (And (Var 'a') (Var 'b')) (Var 'c'), "")]
--   parse prop "a&b|c" deu [(Or (And (Var 'a') (Var 'b')) (Var 'c'), "")]
--   parse prop "a&(b|c)" deu [(And (Var 'a') (Or (Var 'b') (Var 'c')), "")]
--   parse prop "!a|a" deu [(Or (Not (Var 'a')) (Var 'a'), "")]
--   parse prop "T&!b" deu [(And (Const True) (Not (Var 'b')), "")]
-- testes corretos, mas ainda não testei casos que devem falhar ou deixar resto ("a&", "(a", "A", "a b") 
