# Trabalho Final de LP 2026-2: Tuplas

Grupo: (nomes dos integrantes)

Interpretador do cálculo lambda tipado feito em aula, com tudo o que vimos
(aritmética, booleanos, relacionais, if, lambda, let) e a funcionalidade nova:
**tuplas** (pares), como em Haskell.

    (e1, e2)     cria um par, de tipo (T1, T2)
    fst e        primeira componente
    snd e        segunda componente

Tuplas maiores são pares dentro de pares: `(1, (true, 3))`.
O `==` e o `!=` também comparam tuplas (exercício 5 da aula 3).

## Compilar e rodar

    happy --ghc Parser.y
    ghc Main.hs
    ./Main < exemplos/07_tupla_swap.lam

No Windows, com Stack:

    stack exec -- happy --ghc Parser.y
    stack ghc -- Main.hs
    Main < exemplos\07_tupla_swap.lam

Cada arquivo em `exemplos/` diz no começo qual é o resultado esperado.

Para ver a execução passo a passo (small-step), no ghci:

    stack ghci Main.hs
    > readFile "exemplos/07_tupla_swap.lam" >>= mapM_ print . execute . typecheck . parser . lexer

## O que mudou em cada arquivo

Cada arquivo alterado tem no topo um comentário com o que mudou e em quais linhas. O `Main.hs` é o da aula, sem mudanças.

- `Lexer.hs`: tokens `,` `fst` `snd` (e os do resto da linguagem); na AST, `Pair`, `Fst`, `Snd` e o tipo `TPair`.
- `Parser.y`: regras `( Exp , Exp )`, `fst`, `snd` e o tipo `( Type , Type )`.
- `TypeChecker.hs`: tipo do par é o par dos tipos; `fst`/`snd` só aceitam tuplas.
- `Interpreter.hs`: par avalia a esquerda e depois a direita; `fst`/`snd` pegam a componente quando o par já é valor.
