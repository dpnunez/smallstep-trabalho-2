
-- Definição das árvore sintática para representação dos programas:

data E = Num Int
      |Var String
      |Soma E E
      |Sub E E
      |Mult E E
   deriving(Eq,Show)

data B = TRUE
      | FALSE
      | Not B
      | And B B
      | Or  B B
      | Leq E E
      | Igual E E  -- verifica se duas expressões aritméticas são iguais
   deriving(Eq,Show)

data C = While B C
    | If B C C
    | Seq C C
    | Atrib E E
    | Skip
    | SevenTimes C   ---- Executa o comando C 7 vezes
    | DoWhile C B      ---- Do C While B: executa C enquanto B avalie para verdadeiro
    | DuplaATrib E E E E -- recebe 2 variáveis e 2 expressões (DuplaATrib (Var v1) (Var v2) e1 e2) e faz v1:=e1 e v2:=e2
    | AtribCond B E E E --- AtribCond b (Var v1) e1 e2: se b for verdade, então faz v1:e1, se B for falso faz v1:=e2
    | Swap E E -- swap(x,y): troca o conteúdo das variáveis x e y 
    | Unless B C C   ---- Unless B C1 C2: se B avalia para falso, então executa C1, caso contrário, executa C2
    | Assert B C     --- caso B avalie para True então executa C. Caso contrário, não faz nada
   deriving(Eq,Show)         

-----------------------------------------------------
-----
----- As próximas funções, servem para manipular a memória (sigma)
-----
------------------------------------------------


--- A próxima linha de código diz que o tipo memória é equivalente a uma lista de tuplas, onde o
--- primeiro elemento da tupla é uma String (nome da variável) e o segundo um Inteiro
--- (conteúdo da variável):


type Memoria = [(String,Int)]

exSigma :: Memoria
exSigma = [ ("x", 10), ("temp",0), ("y",0)]


--- A função procuraVar recebe uma memória, o nome de uma variável e retorna o conteúdo
--- dessa variável na memória. Exemplo:
---
--- *Main> procuraVar exSigma "x"
--- 10


procuraVar :: Memoria -> String -> Int
procuraVar [] s = error ("Variavel " ++ s ++ " nao definida no estado")
procuraVar ((s,i):xs) v
  | s == v     = i
  | otherwise  = procuraVar xs v


--- A função mudaVar, recebe uma memória, o nome de uma variável e um novo conteúdo para essa
--- variável e devolve uma nova memória modificada com a varíável contendo o novo conteúdo. A
--- chamada
---
--- *Main> mudaVar exSigma "temp" 20
--- [("x",10),("temp",20),("y",0)]
---
---
--- essa chamada é equivalente a operação exSigma[temp->20]

mudaVar :: Memoria -> String -> Int -> Memoria
mudaVar [] v n = error ("Variavel " ++ v ++ " nao definida no estado")
mudaVar ((s,i):xs) v n
  | s == v     = ((s,n):xs)
  | otherwise  = (s,i): mudaVar xs v n


-------------------------------------
---
--- Completar os casos comentados das seguintes funções:
---
---------------------------------

smallStepE :: (E, Memoria) -> (E, Memoria)
smallStepE (Var x, s)                  = (Num (procuraVar s x), s)
smallStepE (Soma (Num n1) (Num n2), s) = (Num (n1 + n2), s)
smallStepE (Soma (Num n) e, s)         = let (el,sl) = smallStepE (e,s)
                                         in (Soma (Num n) el, sl)
smallStepE (Soma e1 e2,s)              = let (el,sl) = smallStepE (e1,s)
                                         in (Soma el e2,sl)
smallStepE (Mult (Num n1) (Num n2), s) = (Num (n1 * n2), s)
smallStepE (Mult (Num n) e, s)         = let (el,sl) = smallStepE (e,s)
                                         in (Mult (Num n) el, sl)
smallStepE (Mult e1 e2,s)              = let (el,sl) = smallStepE (e1,s)
                                         in (Mult el e2,sl)
smallStepE (Sub (Num n1) (Num n2), s) = (Num (n1 - n2), s)
smallStepE (Sub (Num n) e, s)         = let (el,sl) = smallStepE (e,s)
                                         in (Sub (Num n) el, sl)
smallStepE (Sub e1 e2,s)              = let (el,sl) = smallStepE (e1,s)
                                         in (Sub el e2,sl)


smallStepB :: (B,Memoria) -> (B, Memoria)
smallStepB (Not TRUE, s)  = (FALSE, s)
smallStepB (Not FALSE, s) = (TRUE, s)
smallStepB (Not b, s)     = let (bl,sl) = smallStepB (b,s)
                              in (Not bl,sl)
smallStepB (And TRUE b, s)  = (b, s)
smallStepB (And FALSE b, s) = (FALSE, s)
smallStepB (And b1 b2, s)  = let (bl,sl) = smallStepB (b1,s)
                               in (And bl b2,sl)
smallStepB (Or TRUE b, s)  = (TRUE, s)
smallStepB (Or FALSE b, s) = (b, s)
smallStepB (Or b1 b2, s)   = let (bl,sl) = smallStepB (b1,s)
                               in (Or bl b2,sl)
smallStepB (Leq (Num n1) (Num n2), s)
    | n1 <= n2 = (TRUE, s)
    | otherwise = (FALSE, s)
smallStepB (Leq (Num n) e, s) = let (el,sl) = smallStepE (e,s)
                                     in (Leq (Num n) el,sl)
smallStepB (Leq e1 e2, s)    = let (el,sl) = smallStepE (e1,s)
                                     in (Leq el e2,sl)
smallStepB (Igual (Num n1) (Num n2), s)
    | n1 == n2 = (TRUE, s)
    | otherwise = (FALSE, s)
smallStepB (Igual (Num n) e, s) = let (el,sl) = smallStepE (e,s)
                                     in (Igual (Num n) el,sl)
smallStepB (Igual e1 e2, s)    = let (el,sl) = smallStepE (e1,s)
                                     in (Igual el e2,sl)

smallStepC :: (C,Memoria) -> (C,Memoria)
smallStepC (If TRUE c1 c2, s)  = (c1, s)
smallStepC (If FALSE c1 c2, s) = (c2, s)
smallStepC (If b c1 c2, s)     = let (bl,sl) = smallStepB (b,s)
                                  in (If bl c1 c2,sl)
smallStepC (Seq Skip c2, s) = (c2, s)
smallStepC (Seq c1 c2, s)   = let (cl,sl) = smallStepC (c1,s)
                                in (Seq cl c2,sl)
smallStepC (Atrib (Var x) (Num n), s) = (Skip, mudaVar s x n)
smallStepC (Atrib (Var x) e, s)       = let (el,sl) = smallStepE (e,s)
                                          in (Atrib (Var x) el,sl)
smallStepC (While b c, s) = (If b (Seq c (While b c)) Skip, s)
smallStepC (SevenTimes c, s) =
    (Seq c (Seq c (Seq c (Seq c (Seq c (Seq c c))))), s)
smallStepC (DoWhile c b, s) = (Seq c (While b c), s)
-- As duas expressoes usam a memoria original; so os valores finais sao gravados.
smallStepC (DuplaATrib (Var v1) (Var v2) (Num n1) (Num n2), s) =
    (Skip, mudaVar (mudaVar s v1 n1) v2 n2)
smallStepC (DuplaATrib (Var v1) (Var v2) (Num n) e2, s) =
    let (el,sl) = smallStepE (e2,s)
    in (DuplaATrib (Var v1) (Var v2) (Num n) el,sl)
smallStepC (DuplaATrib (Var v1) (Var v2) e1 e2, s) =
    let (el,sl) = smallStepE (e1,s)
    in (DuplaATrib (Var v1) (Var v2) el e2,sl)
smallStepC (AtribCond b (Var v1) e1 e2, s) =
    (If b (Atrib (Var v1) e1) (Atrib (Var v1) e2), s)
smallStepC (Swap (Var v1) (Var v2), s) =
    (DuplaATrib (Var v1) (Var v2) (Var v2) (Var v1), s)
smallStepC (Unless b c1 c2, s) = (If b c2 c1, s)
 -- Assert B C     --- caso B avalie para True então executa C. Caso contrário, não faz nada

----------------------
--  INTERPRETADORES
----------------------


--- Interpretador para Expressões Aritméticas:
isFinalE :: E -> Bool
isFinalE (Num n) = True
isFinalE _       = False


interpretadorE :: (E,Memoria) -> (E, Memoria)
interpretadorE (e,s) = if (isFinalE e) then (e,s) else interpretadorE (smallStepE (e,s))

--- Interpretador para expressões booleanas


isFinalB :: B -> Bool
isFinalB TRUE    = True
isFinalB FALSE   = True
isFinalB _       = False

interpretadorB :: (B,Memoria) -> (B, Memoria)
interpretadorB (b,s) = if (isFinalB b) then (b,s) else interpretadorB (smallStepB (b,s))


-- Interpretador da Linguagem Imperativa

isFinalC :: C -> Bool
isFinalC Skip    = True
isFinalC _       = False

interpretadorC :: (C,Memoria) -> (C, Memoria)
interpretadorC (c,s) = if (isFinalC c) then (c,s) else interpretadorC (smallStepC (c,s))


--------------------------------------
---
--- Exemplos de programas para teste
---
--- O ALUNO DEVE IMPLEMENTAR EXEMPLOS DE PROGRAMAS QUE USEM 
--- OS COMANDOS NOVOS PRINCIPALMENTE O TRATAMENTO DE EXCEÇÕES
--

exSigma2 :: Memoria
exSigma2 = [("x",3), ("y",0), ("z",0)]


---
--- O progExp1 é um programa que usa apenas a semântica das expressões aritméticas. Esse
--- programa já é possível rodar com a implementação que fornecida:

progExp1 :: E
progExp1 = Soma (Num 3) (Soma (Var "x") (Var "y"))

---
--- para rodar:
-- A função smallStepE anda apenas um passo na avaliação da Expressão

-- *Main> smallStepE (progExp1, exSigma)
-- (Soma (Num 3) (Soma (Num 10) (Var "y")),[("x",10),("temp",0),("y",0)])

-- Note que no exemplo anterior, o (Var "x") foi substituido por (Num 10)

-- Para avaliar a expressão até o final, deve-se usar o interpretadorE:

-- *Main> interpretadorE (progExp1 , exSigma)
-- (Num 13,[("x",10),("temp",0),("y",0)])

-- *Main> interpretadorE (progExp1 , exSigma2)
-- (Num 6,[("x",3),("y",0),("z",0)])


--- Para rodar os próximos programas é necessário primeiro implementar as regras que faltam
--- e descomentar os respectivos interpretadores


---
--- Exemplos de expressões booleanas:


teste1 :: B
teste1 = (Leq (Soma (Num 3) (Num 3))  (Mult (Num 2) (Num 3)))

teste2 :: B
teste2 = (Leq (Soma (Var "x") (Num 3))  (Mult (Num 2) (Num 3)))


---
-- Exemplos de Programas Imperativos:

testec1 :: C
testec1 = (Seq (Seq (Atrib (Var "z") (Var "x")) (Atrib (Var "x") (Var "y"))) 
               (Atrib (Var "y") (Var "z")))

fatorial :: C
fatorial = (Seq (Atrib (Var "y") (Num 1))
                (While (Not (Igual (Var "x") (Num 1)))
                       (Seq (Atrib (Var "y") (Mult (Var "y") (Var "x")))
                            (Atrib (Var "x") (Sub (Var "x") (Num 1))))))

testeSub :: E
testeSub = Sub (Soma (Var "x") (Num 2)) (Soma (Num 1) (Num 1))

-- Execute todos os testes com: runghc SmallStep.hs; no GHCi, use main.
testes :: [(String, Bool)]
testes =
    [ ("Sub: reduz primeiro a esquerda", smallStepE (testeSub, exSigma2) == (Sub (Soma (Num 3) (Num 2)) (Soma (Num 1) (Num 1)), exSigma2))
    , ("Sub: reduz a direita quando a esquerda e numero", smallStepE (Sub (Num 5) (Soma (Num 1) (Num 1)), exSigma2) == (Sub (Num 5) (Num 2), exSigma2))
    , ("Sub: resultado final", interpretadorE (testeSub, exSigma2) == (Num 3, exSigma2))
    , ("Sub: resultado negativo", interpretadorE (Sub (Num 1) (Num 3), exSigma2) == (Num (-2), exSigma2))
    , ("Not: True", smallStepB (Not TRUE, exSigma2) == (FALSE, exSigma2))
    , ("Not: False", smallStepB (Not FALSE, exSigma2) == (TRUE, exSigma2))
    , ("Not: um passo interno", smallStepB (testeNot, exSigma2) == (Not FALSE, exSigma2))
    , ("Not: resultado final", interpretadorB (testeNot, exSigma2) == (TRUE, exSigma2))
    , ("Booleanos: valores finais", interpretadorB (TRUE, exSigma2) == (TRUE, exSigma2) && interpretadorB (FALSE, exSigma2) == (FALSE, exSigma2))
    , ("And: passo a esquerda", smallStepB (testeAnd, exSigma2) == (And TRUE (Not TRUE), exSigma2))
    , ("And: True devolve a direita sem avaliar", smallStepB (And TRUE (Not TRUE), exSigma2) == (Not TRUE, exSigma2))
    , ("And: curto-circuito", interpretadorB (And FALSE (Leq (Var "ausente") (Num 0)), exSigma2) == (FALSE, exSigma2))
    , ("And: resultado final", interpretadorB (testeAnd, exSigma2) == (FALSE, exSigma2))
    , ("Or: passo a esquerda", smallStepB (testeOr, exSigma2) == (Or FALSE (Not FALSE), exSigma2))
    , ("Or: False devolve a direita sem avaliar", smallStepB (Or FALSE (Not FALSE), exSigma2) == (Not FALSE, exSigma2))
    , ("Or: curto-circuito", interpretadorB (Or TRUE (Leq (Var "ausente") (Num 0)), exSigma2) == (TRUE, exSigma2))
    , ("Or: resultado final", interpretadorB (testeOr, exSigma2) == (TRUE, exSigma2))
    , ("Leq: passo a esquerda", smallStepB (testeLeq, exSigma2) == (Leq (Soma (Num 3) (Num 1)) (Mult (Num 2) (Num 2)), exSigma2))
    , ("Leq: passo a direita", smallStepB (Leq (Num 4) (Mult (Num 2) (Num 2)), exSigma2) == (Leq (Num 4) (Num 4), exSigma2))
    , ("Leq: igualdade", interpretadorB (testeLeq, exSigma2) == (TRUE, exSigma2))
    , ("Leq: menor", interpretadorB (Leq (Num 1) (Num 2), exSigma2) == (TRUE, exSigma2))
    , ("Leq: maior", interpretadorB (Leq (Num 3) (Num 2), exSigma2) == (FALSE, exSigma2))
    , ("Igual: passo a esquerda", smallStepB (testeIgual, exSigma2) == (Igual (Soma (Num 3) (Num 1)) (Mult (Num 2) (Num 2)), exSigma2))
    , ("Igual: passo a direita", smallStepB (Igual (Num 4) (Mult (Num 2) (Num 2)), exSigma2) == (Igual (Num 4) (Num 4), exSigma2))
    , ("Igual: igualdade", interpretadorB (testeIgual, exSigma2) == (TRUE, exSigma2))
    , ("Igual: menor", interpretadorB (Igual (Num 1) (Num 2), exSigma2) == (FALSE, exSigma2))
    , ("Igual: maior", interpretadorB (Igual (Num 3) (Num 2), exSigma2) == (FALSE, exSigma2))
    , ("Atrib: reduz expressao sem mudar memoria", smallStepC (testeAtrib, exSigma2) == (Atrib (Var "y") (Soma (Num 3) (Num 1)), exSigma2))
    , ("Atrib: grava apenas o valor final", smallStepC (Atrib (Var "y") (Num 4), exSigma2) == (Skip, [("x",3),("y",4),("z",0)]))
    , ("Atrib: resultado final", interpretadorC (testeAtrib, exSigma2) == (Skip, [("x",3),("y",4),("z",0)]))
    , ("Skip: configuracao final", interpretadorC (Skip, exSigma2) == (Skip, exSigma2))
    , ("Seq: propaga memoria do primeiro comando", smallStepC (testeAtribSeq, exSigma2) == (Seq Skip (Atrib (Var "y") (Soma (Var "x") (Num 3))), [("x",4),("y",0),("z",0)]))
    , ("Seq: remove Skip em passo separado", smallStepC (Seq Skip testeAtrib, exSigma2) == (testeAtrib, exSigma2))
    , ("Seq: resultado final", interpretadorC (testeAtribSeq, exSigma2) == (Skip, [("x",4),("y",7),("z",0)]))
    , ("Seq: troca de variaveis do exemplo original", interpretadorC (testec1, exSigma2) == (Skip, [("x",0),("y",3),("z",3)]))
    , ("If: reduz somente a condicao", smallStepC (testeIfVerdadeiro, exSigma2) == (If (Igual (Num 3) (Num 3)) (Atrib (Var "y") (Num 1)) (Atrib (Var "y") (Num 2)), exSigma2))
    , ("If: escolhe ramo em passo separado", smallStepC (If TRUE testeAtrib Skip, exSigma2) == (testeAtrib, exSigma2))
    , ("If: ramo verdadeiro", interpretadorC (testeIfVerdadeiro, exSigma2) == (Skip, [("x",3),("y",1),("z",0)]))
    , ("If: ramo falso", interpretadorC (testeIfFalso, exSigma2) == (Skip, [("x",3),("y",2),("z",0)]))
    , ("If: nao executa ramo descartado", interpretadorC (If FALSE (Atrib (Var "y") (Var "ausente")) Skip, exSigma2) == (Skip, exSigma2))
    , ("While: desenrola sem avaliar condicao", smallStepC (While FALSE testeAtrib, exSigma2) == (If FALSE (Seq testeAtrib (While FALSE testeAtrib)) Skip, exSigma2))
    , ("While: zero iteracoes", interpretadorC (While FALSE testeAtrib, exSigma2) == (Skip, exSigma2))
    , ("While: reavalia condicao a cada iteracao", interpretadorC (testeIncWhile, exSigma2) == (Skip, [("x",11),("y",0),("z",0)]))
    , ("While: fatorial original", interpretadorC (fatorial, exSigma2) == (Skip, [("x",1),("y",6),("z",0)]))
    , ("SevenTimes: expande sete copias sem executar", smallStepC (SevenTimes testeAtrib, exSigma2) == (Seq testeAtrib (Seq testeAtrib (Seq testeAtrib (Seq testeAtrib (Seq testeAtrib (Seq testeAtrib testeAtrib))))), exSigma2))
    , ("SevenTimes: sete incrementos", interpretadorC (testeSevenTimes, exSigma2) == (Skip, [("x",3),("y",0),("z",7)]))
    , ("SevenTimes: corpo Skip", interpretadorC (SevenTimes Skip, exSigma2) == (Skip, exSigma2))
    , ("DoWhile: expande antes de executar", smallStepC (DoWhile testeAtrib FALSE, exSigma2) == (Seq testeAtrib (While FALSE testeAtrib), exSigma2))
    , ("DoWhile: executa uma vez com condicao falsa", interpretadorC (DoWhile testeAtrib FALSE, exSigma2) == (Skip, [("x",3),("y",4),("z",0)]))
    , ("DoWhile: repete enquanto verdadeiro", interpretadorC (testeDoWhile, exSigma2) == (Skip, [("x",0),("y",0),("z",0)]))
    , ("DuplaATrib: reduz a primeira sem gravar", smallStepC (testeDuplaAtrib, exSigma2) == (DuplaATrib (Var "x") (Var "y") (Num 0) (Var "x"), exSigma2))
    , ("DuplaATrib: reduz a segunda sem gravar", smallStepC (DuplaATrib (Var "x") (Var "y") (Num 0) (Var "x"), exSigma2) == (DuplaATrib (Var "x") (Var "y") (Num 0) (Num 3), exSigma2))
    , ("DuplaATrib: troca usando memoria original", interpretadorC (testeDuplaAtrib, exSigma2) == (Skip, [("x",0),("y",3),("z",0)]))
    , ("DuplaATrib: expressoes compostas usam memoria original", interpretadorC (DuplaATrib (Var "x") (Var "y") (Soma (Var "x") (Num 1)) (Soma (Var "x") (Num 2)), exSigma2) == (Skip, [("x",4),("y",5),("z",0)]))
    , ("DuplaATrib: mesma variavel recebe o segundo valor", interpretadorC (DuplaATrib (Var "x") (Var "x") (Num 1) (Var "x"), exSigma2) == (Skip, exSigma2))
    , ("AtribCond: expande sem avaliar", smallStepC (testeAtribCond, exSigma2) == (If (Leq (Var "x") (Num 3)) (Atrib (Var "y") (Num 1)) (Atrib (Var "y") (Num 2)), exSigma2))
    , ("AtribCond: ramo verdadeiro", interpretadorC (testeAtribCond, exSigma2) == (Skip, [("x",3),("y",1),("z",0)]))
    , ("AtribCond: ramo falso", interpretadorC (testeAtribCondFalso, exSigma2) == (Skip, [("x",3),("y",2),("z",0)]))
    , ("AtribCond: ignora expressao descartada", interpretadorC (AtribCond TRUE (Var "y") (Num 1) (Var "ausente"), exSigma2) == (Skip, [("x",3),("y",1),("z",0)]))
    , ("Swap: expande para atribuicao simultanea", smallStepC (testeSwap, exSigma2) == (testeDuplaAtrib, exSigma2))
    , ("Swap: troca valores", interpretadorC (testeSwap, exSigma2) == (Skip, [("x",0),("y",3),("z",0)]))
    , ("Swap: mesma variavel", interpretadorC (Swap (Var "x") (Var "x"), exSigma2) == (Skip, exSigma2))
    , ("Unless: inverte os ramos do If", smallStepC (Unless FALSE testeAtrib Skip, exSigma2) == (If FALSE Skip testeAtrib, exSigma2))
    , ("Unless: condicao falsa executa primeiro ramo", interpretadorC (testeUnless, exSigma2) == (Skip, [("x",3),("y",1),("z",0)]))
    , ("Unless: condicao verdadeira executa segundo ramo", interpretadorC (testeUnlessVerdadeiro, exSigma2) == (Skip, [("x",3),("y",2),("z",0)]))
    , ("Unless: nao executa ramo descartado", interpretadorC (Unless TRUE (Atrib (Var "y") (Var "ausente")) Skip, exSigma2) == (Skip, exSigma2))
    , ("Final: exemplo do Big-Step com If provisorio", interpretadorC (progTesteTodosComandos, exSigma2) == (Skip, [("x",9),("y",4),("z",17)]))
    , ("Final: expressao original na primeira memoria", interpretadorE (progExp1, exSigma) == (Num 13, exSigma))
    , ("Final: expressao original na segunda memoria", interpretadorE (progExp1, exSigma2) == (Num 6, exSigma2))
    , ("Final: booleano original verdadeiro", interpretadorB (teste1, exSigma2) == (TRUE, exSigma2))
    , ("Final: booleano original falso", interpretadorB (teste2, exSigma) == (FALSE, exSigma))
    ]

main :: IO ()
main = do
    mapM_ (\(nome, passou) -> if passou then putStrLn ("OK: " ++ nome) else error ("FALHOU: " ++ nome)) testes
    putStrLn (show (length testes) ++ " testes passaram.")

testeNot :: B
testeNot = Not (Not TRUE)

testeAnd :: B
testeAnd = And (Not FALSE) (Not TRUE)

testeOr :: B
testeOr = Or (Not TRUE) (Not FALSE)

testeLeq :: B
testeLeq = Leq (Soma (Var "x") (Num 1)) (Mult (Num 2) (Num 2))

testeIgual :: B
testeIgual = Igual (Soma (Var "x") (Num 1)) (Mult (Num 2) (Num 2))

testeAtrib :: C
testeAtrib = Atrib (Var "y") (Soma (Var "x") (Num 1))

testeAtribSeq :: C
testeAtribSeq = Seq (Atrib (Var "x") (Num 4))
                    (Atrib (Var "y") (Soma (Var "x") (Num 3)))

testeIfVerdadeiro :: C
testeIfVerdadeiro = If (Igual (Var "x") (Num 3))
                       (Atrib (Var "y") (Num 1))
                       (Atrib (Var "y") (Num 2))

testeIfFalso :: C
testeIfFalso = If (Igual (Var "x") (Num 4))
                  (Atrib (Var "y") (Num 1))
                  (Atrib (Var "y") (Num 2))

testeIncWhile :: C
testeIncWhile = Seq (Atrib (Var "x") (Num 0))
                    (While (Leq (Var "x") (Num 10))
                           (Atrib (Var "x") (Soma (Var "x") (Num 1))))

testeSevenTimes :: C
testeSevenTimes = SevenTimes (Atrib (Var "z") (Soma (Var "z") (Num 1)))

testeDoWhile :: C
testeDoWhile = DoWhile (Atrib (Var "x") (Sub (Var "x") (Num 1)))
                           (Leq (Num 1) (Var "x"))

testeDuplaAtrib :: C
testeDuplaAtrib = DuplaATrib (Var "x") (Var "y") (Var "y") (Var "x")

testeAtribCond :: C
testeAtribCond = AtribCond (Leq (Var "x") (Num 3)) (Var "y") (Num 1) (Num 2)

testeAtribCondFalso :: C
testeAtribCondFalso = AtribCond (Leq (Num 4) (Var "x")) (Var "y") (Num 1) (Num 2)

testeSwap :: C
testeSwap = Swap (Var "x") (Var "y")

testeUnless :: C
testeUnless = Unless (Leq (Var "x") (Num 2))
                      (Atrib (Var "y") (Num 1))
                      (Atrib (Var "y") (Num 2))

testeUnlessVerdadeiro :: C
testeUnlessVerdadeiro = Unless (Leq (Var "x") (Num 3))
                                (Atrib (Var "y") (Num 1))
                                (Atrib (Var "y") (Num 2))

-- Mesmo exemplo final do trabalho 1, com memoria inicial {x=3, y=0, z=0}.
-- (x,y):=(1,2); repetir 7 vezes z:=z+1; fazer x:=x+1 enquanto x<=3;
-- y:=(x<=4 ? y+z : 0); trocar(x,y); unless x<=y: z:=z+x, senao z:=0;
-- se z==16: z:=z+1, senao Skip. Resultado esperado: {x=9, y=4, z=17}.
progTesteTodosComandos :: C
progTesteTodosComandos =
    Seq (DuplaATrib (Var "x") (Var "y") (Num 1) (Num 2))
    (Seq (SevenTimes (Atrib (Var "z") (Soma (Var "z") (Num 1))))
    (Seq (DoWhile (Atrib (Var "x") (Soma (Var "x") (Num 1)))
                  (Leq (Var "x") (Num 3)))
    (Seq (AtribCond (Leq (Var "x") (Num 4)) (Var "y")
                    (Soma (Var "y") (Var "z")) (Num 0))
    (Seq (Swap (Var "x") (Var "y"))
    (Seq (Unless (Leq (Var "x") (Var "y"))
                 (Atrib (Var "z") (Soma (Var "z") (Var "x")))
                 (Atrib (Var "z") (Num 0)))
         -- Substituicao provisoria do Assert por If: aguardando retorno do professor.
         (If (Igual (Var "z") (Num 16))
             (Atrib (Var "z") (Soma (Var "z") (Num 1))) Skip))))))

-- No GHCi: interpretadorC (progTesteTodosComandos, exSigma2)
-- (Skip,[("x",9),("y",4),("z",17)])
