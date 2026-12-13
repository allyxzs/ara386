# ARA 386 — Teoria das tranças em PureScript

![logo](assets/logo.svg)

**Cordões que não se soltam**

![demo](assets/demo.gif)

Macramê sobre a mesa de madeira: cordões coloridos, pinos, etiquetas
escritas à mão — e, por baixo da artesania, o grupo de tranças
$B_n$ inteiro. As relações de Artin, a forma normal de Garside que
decide quando duas palavras são a mesma trança, a representação de
Burau, o fecho que transforma tranças em nós e o polinômio de
Alexander que sai dele. Todo o núcleo matemático é escrito em
**PureScript**, compilado pelo `purs` para JavaScript e executado
pelo Node — sem nenhum pacote externo: até o Prelude é um mínimo
vendorizado no próprio repositório (`src/Prelude.purs`).

![print](assets/print.png)

![gráfico](assets/grafico.svg)

## Perguntas e respostas

| Pergunta | Resposta |
|---|---|
| σ1σ2σ1 e σ2σ1σ2 são a mesma trança? | Sim: as duas têm forma normal **Δ**, a meia-volta |
| E σ1σ3 contra σ3σ1 em B4? | Iguais (comutação distante); já σ1σ2 ≠ σ2σ1 |
| Forma normal de (σ1σ2⁻¹)² em B3? | **Δ⁻² · [σ1] · [σ1σ2] · [σ2] · [σ2σ1]** (ínfimo −2, comprimento canônico 4) |
| O que é Δ² = (σ1σ2)³? | A volta inteira: é **central** em B3 e cada par de cordões se enlaça uma vez |
| Burau reduzida de σ1σ2 em B3? | [[0, −t], [t, −t]], com determinante t² = (−t)² |
| Fecho de σ1³ em B2? | O **trevo**: Δ(t) = t − 1 + t⁻¹, determinante 3, gênero 1 |
| Fecho de (σ1σ2)² em B3? | O mesmo trevo, pelo mesmo Δ(t) |
| Fecho de (σ1σ2⁻¹)²? | O **figura-oito**: Δ(t) = −t + 3 − t⁻¹, determinante 5 |
| Fecho de σ1σ2⁻¹? | O nó trivial: Δ(t) = 1 |
| Fecho de (σ1σ2)⁵? | O nó tórico T(3,5): Δ(t) = t⁴ − t³ + t − 1 + t⁻¹ − t⁻³ + t⁻⁴, gênero 4 |
| Fecho de σ1² em B2? | O enlace de **Hopf**: 2 componentes, enlace 1 |
| A13 = σ2σ1²σ2⁻¹ é pura? | Sim, e lk(1,3) = 1 (os outros enlaces são 0) |
| σ1 age como no grupo livre? | x1 ↦ x1x2x1⁻¹, x2 ↦ x1, x3 ↦ x3; o produto x1x2x3 é preservado |

## Como rodar

Requer o **PureScript 0.15.15** (release oficial do `purs`) e o
**Node** (testado com Node 20+). O lançador procura o `purs` nesta
ordem: `$PURS_BIN`, `~/purescript-ara386/purs`, `./purescript/purs`
e `purs` no PATH; e o Node em `$NODE_BIN`, no PATH ou em
`/usr/bin/node`.

```sh
# instalar o purs (uma vez)
curl -sL -o /tmp/purescript.tar.gz \
  https://github.com/purescript/purescript/releases/download/v0.15.15/linux64.tar.gz
mkdir -p ~/purescript-ara386
tar xzf /tmp/purescript.tar.gz -C ~/purescript-ara386 \
  --strip-components=1 --no-same-owner

chmod +x bin/ara386
./bin/ara386 --version
./bin/ara386 demo
./bin/ara386 normal 3 "1 -2 1 -2"
make test
make serve   # http://127.0.0.1:3860
```

Na primeira invocação (ou quando um fonte muda) o lançador compila
`src/*.purs` para `output/` com o `purs`; `output/` não é
versionado (`make clean` apaga). As invocações seguintes só rodam o
JavaScript gerado no Node.

Uma palavra de trança é uma lista de inteiros: `k` denota σk e
`-k` denota σk⁻¹, lidos de cima para baixo no diagrama
(σi cruza o cordão da posição i **por cima** do da posição i+1).
`n` vai de 2 a 8.

Saída real de `./bin/ara386 normal 3 "1 -2 1 -2"`:

```text
Trança em B3: σ1 σ2^-1 σ1 σ2^-1
Forma normal de Garside: Δ^-2 · [σ1] · [σ1σ2] · [σ2] · [σ2σ1]
  ínfimo m = -2, comprimento canônico r = 4, sup = m + r = 2
  permutação (rótulo em cada posição): [3, 1, 2]
  soma de expoentes: 0 · pura? não
```

Saída real de `./bin/ara386 fecho 3 "1 -2 1 -2"`:

```text
Fecho de σ1 σ2^-1 σ1 σ2^-1 em B3:
  componentes: 1 · soma de expoentes (writhe): 0
  polinômio de Alexander: Δ(t) = -t + 3 - t^-1 · determinante do nó: 5
```

## Comandos

| Comando | O que faz |
|---|---|
| `--version` | `ARA 386 1.0.0` |
| `demo` | demonstração determinística completa (104 linhas) |
| `relacoes` | relações de Artin, comutação distante, Δ e Δ² central |
| `normal [n] [palavra]` | forma normal de Garside Δ^m A1···Ar |
| `burau [n] [palavra]` | matriz de Burau reduzida e seu determinante |
| `fecho [n] [palavra]` | componentes, writhe, Alexander, determinante, gênero |
| `enlace [n] [palavra]` | pureza e matriz de enlace lk(a,b) |
| `artin [n] [palavra]` | ação de Artin sobre o grupo livre F_n |
| `grafico` | SVG dos diagramas σ1σ2σ1 = σ2σ1σ2 (stdout) |
| `pagina` | página HTML do macramê (stdout) |
| `api <rota> [n] [palavra]` | JSON: `resumo`, `relacoes`, `normal`, `burau`, `fecho`, `enlace` |
| `testes` | 77 verificações internas em PureScript |
| `ajuda` | ajuda |

Sem argumentos de palavra, cada comando usa um exemplo padrão
(`normal` usa o figura-oito, `fecho` o trevo σ1³ etc.).

## Web e API

`make serve` sobe um despachante Python mínimo em **127.0.0.1:3860**
(o núcleo é todo PureScript; o despachante só repassa rotas). A
página é o cartão de macramê: tábuas de madeira, papel creme,
cordões coloridos e etiquetas.

- `GET /` — página do macramê
- `GET /api/resumo`, `/api/relacoes` — JSON
- `GET /api/normal?n=3&palavra=1,2,1`, `/api/burau`, `/api/fecho`,
  `/api/enlace` — JSON com `n` de 2 a 8 e palavra de inteiros
  separados por vírgula, com 1 ≤ |k| < n (fora disso, 400)
- rota desconhecida: 404; método diferente de GET: 405

Exemplo real de `GET /api/fecho?n=2&palavra=1,1,1`:

```json
{"n":2,"palavra":[1,1,1],"componentes":1,"expoente":3,"alexander":"t - 1 + t^-1","determinante_do_no":3,"genero_de_seifert":1}
```

## A matemática, nó a nó

**Nó 1 — o grupo.** $B_n$ é gerado por σ1, …, σ(n−1) com as
relações de Artin σiσ(i+1)σi = σ(i+1)σiσ(i+1) e σiσj = σjσi para
|i−j| > 1. A meia-volta Δ (todos os cordões girando meia vez) tem
quadrado Δ², a volta inteira, que é central.

**Nó 2 — forma normal de Garside.** Toda trança se escreve de modo
único como Δ^m A1···Ar, com Ai simples (tranças de permutação:
cada par cruza no máximo uma vez), Ai ≠ e, Δ, e fatoração
*left-weighted*: ∂(Ai) ∧ A(i+1) = e, onde ∂(A) = A⁻¹Δ e ∧ é o
encontro na ordem fraca das permutações. O núcleo implementa o
algoritmo completo: inversos viram Δ⁻¹ vezes um simples (mover Δ⁻¹
para a esquerda conjuga σj em σ(n−j)) e a palavra positiva é
fatorada reparando pares vizinhos, transferindo
g = ∂(Aj) ∧ A(j+1) da direita para a esquerda. Igualdade de
tranças vira igualdade de formas normais — é assim que
σ1σ2σ1 = σ2σ1σ2 é *provado* pelo programa, não só ilustrado.

**Nó 3 — Burau.** A representação de Burau reduzida manda B_n em
matrizes (n−1)×(n−1) sobre ℤ[t, t⁻¹]: em B3,
σ1 ↦ [[−t, 1], [0, 1]] e σ2 ↦ [[1, 0], [t, −t]] (a convenção
geral está documentada em `src/Main.purs`). O determinante é
(−t)^(soma de expoentes) e a volta inteira age como t³·I em B3.

**Nó 4 — o fecho.** Ligando as pontas de baixo às de cima, toda
trança fecha num enlace, e todo enlace é fecho de alguma trança
(Alexander). As componentes são os ciclos da permutação; para um
nó, Δ(t) ~ det(I − Burau_red(β)) / (1 + t + … + t^(n−1)),
normalizado simétrico com Δ(1) = 1, e o determinante do nó é
|Δ(−1)|. Para tranças positivas o gênero da superfície de Seifert
canônica é (2 − n + expoente − componentes)/2.

**Nó 5 — puras e enlace.** Numa trança pura cada cordão volta ao
seu lugar; lk(a,b) é metade da soma dos sinais dos cruzamentos
entre a e b. Os geradores padrão A12 = σ1² e A13 = σ2σ1²σ2⁻¹ têm
um único enlace não nulo, e a volta inteira enlaça cada par uma vez.

**Nó 6 — Markov e Artin.** Conjugação e estabilização não mudam o
fecho (σ1³ em B2 e σ1³σ2 em B3 fecham no mesmo trevo, com o mesmo
Δ(t)). A ação de Artin sobre o grupo livre F_n
(σi: xi ↦ xi·x(i+1)·xi⁻¹, x(i+1) ↦ xi) é fiel e preserva o
produto x1···xn.

## Testes

```sh
make test
```

77 verificações internas em PureScript (relações em B3–B5, formas
normais exatas, expoente/permutação reconstruídos da forma normal,
fatoração left-weighted, matrizes de Burau e seus inversos,
Alexander de trevo/figura-oito/T(3,5)/T(4,3), determinantes,
enlaces, ação de Artin, gráfico/página/API) e testes de integração
em shell, incluindo o `grafico.svg` byte-idêntico ao gerado pelo
núcleo.

## Estrutura

```text
bin/ara386            lançador (compila com o purs e roda no Node)
src/Main.purs         núcleo completo em PureScript
src/Main.js           FFI: argv/stdout e primitivas de Array/String
src/Prelude.purs      Prelude mínimo vendorizado (sem pacotes)
src/Prelude.js        primitivas aritméticas do Prelude mínimo
src/run.mjs           importa output/Main/index.js e chama main()
src/web.py            despachante web mínimo (127.0.0.1:3860)
tests/testes.sh       integração
tools/make_gifs.py    gera demo.gif e print.png da demo real
assets/               logo.svg, grafico.svg, demo.gif, print.png
output/               JavaScript gerado pelo purs (não versionado)
```

## Ressalvas honestas

- A forma normal decide igualdade de **tranças**; igualdade de
  **fechos** é o problema de Markov (conjugação + estabilização),
  que o programa ilustra mas não decide em geral.
- Burau é fiel em B3, a fidelidade em B4 é um problema aberto e
  para n ≥ 5 ela **não** é fiel (Bigelow, 1999). Aqui ela é usada
  para o polinômio de Alexander, não como teste de igualdade.
- O polinômio de Alexander não distingue todos os nós (nós
  diferentes podem ter o mesmo Δ(t)); ele é calculado só quando o
  fecho tem uma componente — para enlaces, a API devolve `null`.
- O gênero reportado é o da superfície de Seifert canônica da
  trança positiva (que, para nós de trança positiva, é o gênero do
  nó); para palavras com inversos, a API devolve `null`.
- O Prelude vendorizado é deliberadamente mínimo: `&&` e `||`
  avaliam os dois lados (sem curto-circuito), e só existem as
  classes de que o núcleo precisa. Não é um substituto do Prelude
  oficial para outros projetos.
- A primeira invocação compila com o `purs` (alguns segundos);
  depois, cada comando é uma partida do Node. Palavras são
  limitadas a 80 geradores e n a 8, por sanidade da CLI/API.

## Licença

MIT © 2026 allyxzs. Veja [LICENSE](LICENSE).
