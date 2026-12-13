# Interpretador em Haskell com tuplas

**Disciplina:** Linguagens de Programação (UFFS)

## Integrantes

- Daniel Altissimo Conrad
- Judah Milhomem Alencar Barros
- Yuri Lanzini

## Sobre o projeto

Interpretador de uma linguagem funcional pequena, escrito em Haskell. A linguagem tem números, booleanos e strings, operadores aritméticos, relacionais e lógicos, `if`, funções lambda com tipo, `let` e **tuplas na forma de pares** (`(e1, e2)`, `fst` e `snd`), que foi a funcionalidade escolhida pelo grupo.

O programa passa por quatro etapas:

| Arquivo | Etapa |
|---|---|
| `Lexer.hs` | Transforma o texto em tokens e define a AST |
| `Parser.y` | Gramática e precedência dos operadores (gerado com Happy) |
| `TypeChecker.hs` | Verifica os tipos antes de executar |
| `Interpreter.hs` | Executa o programa (semântica de grande passo) |
| `Main.hs` | Lê o programa, chama as etapas e mostra o resultado |

Exemplos da sintaxe:

```
let x = 2 in x ^ 3 + 1
(\x:Int. x + 1) 4
if 1 < 2 && true then "ok" ++ "!" else "no"
let p = (2, 3) in fst p * snd p
(\p:(Int, Int). fst p + snd p) (4, 5)
```

Tipos disponíveis: `Int`, `Bool`, `String` e pares `(T1, T2)`.

## Requisitos

- GHC
- Happy

## Como compilar

Na pasta do projeto:

```
happy Parser.y -o Parser.hs
ghc -o calc Main.hs
```

## Como executar

O programa lê a expressão da entrada padrão:

```
echo 'let x = 2 in x ^ 3 + 1' | ./calc
```

## Como rodar os testes

O arquivo `testes.sh` compila o projeto e roda os testes da base da linguagem e das tuplas. Coloque-o na mesma pasta de `Main.hs` e `Parser.y` e execute:

```
bash testes.sh
```

Aperte **Enter** para passar de um teste para o próximo.
