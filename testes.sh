#!/bin/bash
# Testes do interpretador (base da linguagem + tuplas).
# Uso: coloque este arquivo na pasta do projeto (onde estao Main.hs e Parser.y) e rode:
#   bash testes.sh
# Ele compila o projeto e depois roda os testes. Aperte Enter para passar ao proximo.
cd "$(dirname "$0")" || exit 1
export LANG=C.UTF-8

echo "Compilando..."
if ! happy Parser.y -o Parser.hs; then echo "ERRO: falha no happy (Parser.y)"; exit 1; fi
if ! ghc -o calc Main.hs > /tmp/ghc_saida.txt 2>&1; then
  echo "ERRO: falha no ghc. Saida:"; cat /tmp/ghc_saida.txt; exit 1
fi
echo "Compilado com sucesso."

teste() {
  echo "----------------------------------------"
  echo "Programa: $1"
  echo -n "Resultado: "
  printf '%s' "$1" | ./calc 2>&1 | head -1
  read -r -p "" _
}

echo
echo "===== BASE DA LINGUAGEM ====="
teste 'let x = 2 in x ^ 3 + 1'
teste '(\x:Int. x + 1) 4'
teste '10 / (5 - 5)'
teste 'if 1 < 2 && true then "ok" ++ "!" else "no"'
teste '1 + true'

echo
echo "===== TUPLAS (PARES) ====="
teste '(1, true)'
teste 'fst (1, true)'
teste 'snd (1, "oi")'
teste 'let p = (2, 3) in fst p * snd p'
teste '(\p:(Int, Int). fst p + snd p) (4, 5)'
teste '(1, 2) == (1, 2)'
teste '((1, 2), 3)'
teste 'fst 3'

echo "----------------------------------------"
echo "Fim dos testes."