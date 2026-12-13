module Exemplos where

import Lexer
import Parser
import TypeChecker
import Interpreter
import Main

-- 1. Exemplo basico: Tupla heterogenea (Int, Bool) combinada com let e if
prog1 :: String
prog1 = "let p = (10, true) in if snd p then fst p + 5 else 0"
-- Resultado esperado: Num 15

-- 2. Funcao que recebe uma tupla como parametro e soma seus elementos
prog2 :: String
prog2 = "let somaPar = \\p : (Int, Int) -> fst p + snd p in somaPar (7, 8)"
-- Resultado esperado: Num 15

-- 3. Funcao que recebe um numero e retorna uma tupla (dobro, ehPar/igual)
prog3 :: String
prog3 = "let analisa = \\x : Int -> (x * 2, x == 10) in snd (analisa 10)"
-- Resultado esperado: Boolean True

-- 4. Tupla contendo uma funcao e um argumento (armazenando comportamento e dado)
prog4 :: String
prog4 = "let pacote = (\\x : Int -> x * 3, 4) in (fst pacote) (snd pacote)"
-- Resultado esperado: Num 12

-- 5. Tuplas aninhadas ((Int, Bool), Int)
prog5 :: String
prog5 = "let aninhada = ((20, false), 5) in if snd (fst aninhada) then 0 else fst (fst aninhada) + snd aninhada"
-- Resultado esperado: Num 25

-- 6. Ordem de avaliacao Call-by-Value dentro da tupla (para demonstrar com runSteps)
prog6 :: String
prog6 = "fst (2 + 3, (\\x : Int -> x * 2) 4)"
-- Resultado esperado: Num 5

-- 7. Exemplos INVALIDOS (devem ser barrados pelo TypeChecker)
erroTipo1 :: String
erroTipo1 = "fst (10 + 5)" -- Erro: fst exige uma tupla, recebeu TInt

erroTipo2 :: String
erroTipo2 = "let f = \\p : (Int, Bool) -> fst p in f (true, 10)" -- Erro: argumento esperado (Int, Bool), recebido (Bool, Int)

-- Funcao auxiliar para rodar todos os exemplos validos de uma vez no GHCi
testarTodos :: IO ()
testarTodos = do
  putStrLn "=== TESTANDO PROGRAMAS VALIDOS ==="
  putStrLn ("1) " ++ prog1 ++ "\n   => " ++ show (run prog1))
  putStrLn ("2) " ++ prog2 ++ "\n   => " ++ show (run prog2))
  putStrLn ("3) " ++ prog3 ++ "\n   => " ++ show (run prog3))
  putStrLn ("4) " ++ prog4 ++ "\n   => " ++ show (run prog4))
  putStrLn ("5) " ++ prog5 ++ "\n   => " ++ show (run prog5))
  putStrLn ("6) " ++ prog6 ++ "\n   => " ++ show (run prog6))