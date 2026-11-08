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