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

-- Etapa 0: tipo de dados para proposições (aula 10)
type Name = Char -- 'x', 'y', 'z', etc.
data Prop = Const Bool      -- constantes (True / False)
          | Var Name        -- variáveis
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
 
-- nome de variável: uma única letra minúscula
name :: Parser Char
name = satisfy isLower
 
-- constante booleana: T ou F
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




-- Etapa 2: avaliação e tabela de verdade (Ficha 5)
 
-- um ambiente associa um valor lógico a cada variável
type Env = [(Name, Bool)]
 
-- lista das variáveis de uma proposição, SEM repetições
vars :: Prop -> [Name]
vars p = nub (varsAll p)
  where
    varsAll (Const _) = []
    varsAll (Var x) = [x]
    varsAll (Not q) = varsAll q
    varsAll (And q r) = varsAll q ++ varsAll r
    varsAll (Or q r) = varsAll q ++ varsAll r
 
-- avaliar uma proposição num ambiente
eval :: Env -> Prop -> Bool
eval _ (Const b) = b
eval env (Var x)   = case lookup x env of
                       Just b  -> b
                       Nothing -> error "undefined variable"
eval env (Not p) = not (eval env p)
eval env (And p q) = eval env p && eval env q
eval env (Or p q) = eval env p || eval env q
 
-- todas as combinações de n valores lógicos (2^n listas)
booleans :: Int -> [[Bool]]
booleans 0 = [[]]
booleans n = [x : xs | x <- [False, True], xs <- booleans (n - 1)]
 
-- tabela de verdade: o valor da proposição para cada atribuição
-- zip associa os nomes das variáveis a cada combinação de booleanos
truthTable :: Prop -> [Bool]
truthTable p = [ eval (zip vs bs) p | bs <- booleans (length vs) ]
  where vs = vars p
 
-- Testes feitos:
--   vars (And (Var 'a') (Or (Var 'b') (Var 'a'))) deu "ab"
--   booleans 2 deu [[False,False],[False,True],[True,False],[True,True]]
--   eval [('a',True)] (Not (Var 'a')) deu False
--   truthTable (And (Var 'a') (Var 'b')) deu [False,False,False,True]
--   truthTable (Or (Var 'a') (Var 'a')) deu [False,True]  (2 linhas, não 4)
--   truthTable (Const True) deu [True]  (sem variáveis: 1 linha)


-- Etapa 3: classificação (TASK 2)

 
-- classificar uma proposição a partir da sua tabela de verdade
classify :: Prop -> String
classify p
  | and table = "TAUTOLOGY" -- verdadeira em todas as linhas
  | not (or table) = "CONTRADICTION" -- falsa em todas as linhas
  | otherwise = "CONTINGENT" -- mistura de verdadeiro e falso
  where table = truthTable p
 
-- Testes feitos:
--   classify (Const True) deu "TAUTOLOGY"
--   classify (And (Var 'a') (Const False)) deu "CONTRADICTION"
--   classify (Var 'a') deu "CONTINGENT"


-- Etapa 4: programa principal (TASK 2)
 
-- lê todo o input, processa linha a linha.
 
main :: IO ()
main
  = do txt <- getContents
       calculator (lines txt)
 
-- ler, classificar e escrever (uma linha de cada vez)
calculator :: [String] -> IO ()
calculator []     = return ()
calculator (l:ls) = do putStrLn (evaluate l)
                       calculator ls
 
-- classificar uma única linha de texto
evaluate :: String -> String
evaluate txt
  = case parse prop txt of
      [ (tree, "") ] -> classify tree
      _              -> "parse error; try again"
        -- TODO: tratar linhas inválidas;
        -- confirmar no Codex se esta mensagem serve (ou se há que ignorar).
 
-- Ainda por fazer: testar com ficheiros de input e output, como no exemplo do enunciado.
--   compilar: ghc Main.hs
--   correr: ./Main < exemplo.txt | diff - esperado.txt