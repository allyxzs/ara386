#!/bin/sh
# Testes de integração do ARA 386.
set -eu
cd "$(dirname "$0")/.."
falhas=0
total=0
conferir() {
    total=$((total + 1))
    if [ "$1" = "$2" ]; then
        :
    else
        falhas=$((falhas + 1))
        echo "FALHOU: $3 (esperado [$2], obtido [$1])"
    fi
}
contem() {
    total=$((total + 1))
    case "$1" in
        *"$2"*) : ;;
        *) falhas=$((falhas + 1)); echo "FALHOU: $3 não contém [$2]" ;;
    esac
}

conferir "$(./bin/ara386 --version)" "ARA 386 1.0.0" "versão"
demo=$(./bin/ara386 demo)
contem "$demo" "σ1 σ2 σ1 = σ2 σ1 σ2" "demo relação de Artin"
contem "$demo" "forma normal da esquerda: Δ" "demo forma normal"
contem "$demo" "Δ^-2 · [σ1] · [σ1σ2] · [σ2] · [σ2σ1]" "demo figura-oito normal"
contem "$demo" "Burau(σ1 σ2 σ1) = Burau(σ2 σ1 σ2)? sim" "demo Burau"
contem "$demo" "polinômio de Alexander: Δ(t) = t - 1 + t^-1" "demo trevo"
contem "$demo" "Δ(t) = -t + 3 - t^-1" "demo figura-oito"
contem "$demo" "nó tórico T(3,5)" "demo T35"
contem "$demo" "lk(1,3) = 1" "demo enlace A13"
contem "$(./bin/ara386 relacoes)" "Comutação distante" "relacoes"
contem "$(./bin/ara386 normal 3 "1 2 1")" "Forma normal de Garside: Δ" "normal"
contem "$(./bin/ara386 normal 3 -1)" "Δ^-1 · [σ1σ2]" "normal inverso"
contem "$(./bin/ara386 burau 3 "1 2")" "[ 0 , -t ]" "burau"
contem "$(./bin/ara386 fecho 2 "1 1 1")" "determinante do nó: 3" "fecho trevo"
contem "$(./bin/ara386 fecho 3 "1 -2 1 -2")" "determinante do nó: 5" "fecho figura-oito"
contem "$(./bin/ara386 enlace 3 "2 1 1 -2")" "pura? sim" "enlace"
contem "$(./bin/ara386 artin 3 1)" "x1 -> x1 x2 x1^-1" "artin"
contem "$(./bin/ara386 api resumo)" '"linguagem":"PureScript"' "api resumo"
contem "$(./bin/ara386 api fecho 2 "1,1,1")" '"determinante_do_no":3' "api fecho"
contem "$(./bin/ara386 api normal 3 "1,2,1")" '"forma_normal":"Δ"' "api normal"
contem "$(./bin/ara386 pagina)" "Teoria das tranças" "página"
contem "$(./bin/ara386 ajuda)" "grafico" "ajuda"

# grafico.svg gerado pelo núcleo deve ser byte-idêntico ao versionado
GRAFICO_TMP="${TMPDIR:-/tmp}/ara386-grafico-teste.svg"
./bin/ara386 grafico > "$GRAFICO_TMP"
total=$((total + 1))
if ! cmp -s "$GRAFICO_TMP" assets/grafico.svg; then
    falhas=$((falhas + 1)); echo "FALHOU: grafico.svg difere do gerado"
fi

# testes internos em PureScript
TESTES_TMP="${TMPDIR:-/tmp}/ara386-testes-teste.txt"
./bin/ara386 testes > "$TESTES_TMP"
contem "$(cat "$TESTES_TMP")" "passaram" "testes PureScript"
total=$((total + 1))
if grep -q "FALHOU" "$TESTES_TMP"; then
    falhas=$((falhas + 1)); echo "FALHOU: testes internos com falha"
fi

echo "Integração: $((total - falhas))/$total passaram"
[ "$falhas" -eq 0 ]
