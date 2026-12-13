-- ARA 386 — Teoria das tranças em PureScript
--
-- "Cordões que não se soltam"
--
-- Núcleo matemático completo em PureScript, sem nenhum pacote
-- externo: o Prelude é o mínimo vendorizado em src/Prelude.purs e o
-- FFI (src/Main.js) só faz entrada/saída e primitivas de
-- Array/String. O purs compila para JavaScript e o Node executa.
--
-- O que o núcleo faz de verdade:
--   * grupo de tranças B_n com os geradores de Artin sigma_1..sigma_{n-1}
--     e as relações sigma_i sigma_{i+1} sigma_i =
--     sigma_{i+1} sigma_i sigma_{i+1} e sigma_i sigma_j = sigma_j sigma_i
--     para |i-j| > 1;
--   * forma normal de Garside Delta^m A_1 ... A_r (fatores simples,
--     isto é, tranças de permutação, em fatoração "left-weighted"),
--     que decide igualdade de tranças;
--   * representação de Burau reduzida, com entradas polinômios de
--     Laurent em t, e o polinômio de Alexander do fecho;
--   * fecho da trança: componentes, soma de expoentes (writhe),
--     gênero da superfície de Seifert de tranças positivas;
--   * tranças puras e matriz de enlace (linking numbers);
--   * ação de Artin sobre o grupo livre F_n.
--
-- Convenções: uma palavra é um Array Int; o inteiro k > 0 denota
-- sigma_k e -k denota sigma_k^-1. As palavras são lidas de cima
-- para baixo no diagrama: primeiro o gerador mais à esquerda.
-- sigma_i cruza o cordão da posição i POR CIMA do da posição i+1.

module Main where

import Prelude

-- FFI -----------------------------------------------------------------------

foreign import data IO :: Type -> Type

foreign import argv :: IO (Array String)
foreign import printStr :: String -> IO Unit
foreign import setExitCode :: Int -> IO Unit
foreign import bindIO :: forall a b. IO a -> (a -> IO b) -> IO b
foreign import pureIO :: forall a. a -> IO a
foreign import mapIO :: forall a b. (a -> b) -> IO a -> IO b

instance functorIO :: Functor IO where
  map = mapIO

instance applyIO :: Apply IO where
  apply mf ma = bindIO mf (\f -> mapIO f ma)

instance applicativeIO :: Applicative IO where
  pure = pureIO

instance bindIOInst :: Bind IO where
  bind = bindIO

instance monadIO :: Monad IO

foreign import arrLength :: forall a. Array a -> Int
foreign import arrIndex :: forall a. Array a -> Int -> a
foreign import arrSlice :: forall a. Array a -> Int -> Int -> Array a
foreign import arrCons :: forall a. a -> Array a -> Array a
foreign import arrSnoc :: forall a. Array a -> a -> Array a
foreign import arrReverse :: forall a. Array a -> Array a

foreign import strLength :: String -> Int
foreign import strSlice :: String -> Int -> Int -> String
foreign import strIndexOf :: String -> String -> Int
foreign import strSplit :: String -> String -> Array String
foreign import strReplaceAll :: String -> String -> String -> String
foreign import parseIntOr :: String -> Int -> Int
foreign import intToNumber :: Int -> Number
foreign import formatFixed :: Number -> Int -> String

-- Tipos auxiliares ----------------------------------------------------------

data Maybe a = Nothing | Just a

fromMaybe :: forall a. a -> Maybe a -> a
fromMaybe d Nothing = d
fromMaybe _ (Just x) = x

isJust :: forall a. Maybe a -> Boolean
isJust (Just _) = true
isJust Nothing = false

-- Listas (arrays) -----------------------------------------------------------

length :: forall a. Array a -> Int
length = arrLength

null :: forall a. Array a -> Boolean
null xs = length xs == 0

at :: forall a. Array a -> Int -> a
at = arrIndex

headOr :: forall a. a -> Array a -> a
headOr d xs = if null xs then d else at xs 0

tail :: forall a. Array a -> Array a
tail xs = arrSlice xs 1 (length xs)

init :: forall a. Array a -> Array a
init xs = arrSlice xs 0 (length xs - 1)

lastOr :: forall a. a -> Array a -> a
lastOr d xs = if null xs then d else at xs (length xs - 1)

range :: Int -> Int -> Array Int
range lo hi =
  if lo > hi then []
  else arrCons lo (range (lo + 1) hi)

replicate :: forall a. Int -> a -> Array a
replicate n x = if n <= 0 then [] else arrCons x (replicate (n - 1) x)

mapArr :: forall a b. (a -> b) -> Array a -> Array b
mapArr f xs = go 0
  where
  go i = if i >= length xs then [] else arrCons (f (at xs i)) (go (i + 1))

filterArr :: forall a. (a -> Boolean) -> Array a -> Array a
filterArr p xs = go 0
  where
  go i =
    if i >= length xs then []
    else if p (at xs i) then arrCons (at xs i) (go (i + 1))
    else go (i + 1)

foldl :: forall a b. (b -> a -> b) -> b -> Array a -> b
foldl f acc xs = go 0 acc
  where
  go i a = if i >= length xs then a else go (i + 1) (f a (at xs i))

foldr :: forall a b. (a -> b -> b) -> b -> Array a -> b
foldr f acc xs = go (length xs - 1) acc
  where
  go i a = if i < 0 then a else go (i - 1) (f (at xs i) a)

sumInt :: Array Int -> Int
sumInt = foldl (+) 0

allArr :: forall a. (a -> Boolean) -> Array a -> Boolean
allArr p xs = foldl (\acc x -> acc && p x) true xs

anyArr :: forall a. (a -> Boolean) -> Array a -> Boolean
anyArr p xs = foldl (\acc x -> acc || p x) false xs

elemInt :: Int -> Array Int -> Boolean
elemInt x xs = anyArr (\y -> y == x) xs

zipWith :: forall a b c. (a -> b -> c) -> Array a -> Array b -> Array c
zipWith f xs ys = go 0
  where
  go i =
    if i >= length xs || i >= length ys then []
    else arrCons (f (at xs i) (at ys i)) (go (i + 1))

concatArr :: forall a. Array (Array a) -> Array a
concatArr = foldl append []

concatMapArr :: forall a b. (a -> Array b) -> Array a -> Array b
concatMapArr f xs = concatArr (mapArr f xs)

joinWith :: String -> Array String -> String
joinWith sep xs = go 0
  where
  go i =
    if i >= length xs then ""
    else if i == 0 then at xs 0 <> go 1
    else sep <> at xs i <> go (i + 1)

eqArrInt :: Array Int -> Array Int -> Boolean
eqArrInt xs ys =
  if length xs /= length ys then false
  else allArr (\i -> at xs i == at ys i) (range 0 (length xs - 1))

eqArrArrInt :: Array (Array Int) -> Array (Array Int) -> Boolean
eqArrArrInt xs ys =
  if length xs /= length ys then false
  else allArr (\i -> eqArrInt (at xs i) (at ys i)) (range 0 (length xs - 1))

-- Aritmética inteira --------------------------------------------------------

absInt :: Int -> Int
absInt x = if x < 0 then 0 - x else x

signInt :: Int -> Int
signInt x = if x > 0 then 1 else if x < 0 then 0 - 1 else 0

powInt :: Int -> Int -> Int
powInt _ 0 = 1
powInt b e = if e < 0 then 0 else b * powInt b (e - 1)

gcdInt :: Int -> Int -> Int
gcdInt a b = go (absInt a) (absInt b)
  where
  go x 0 = x
  go x y = go y (x `mod` y)

showInt :: Int -> String
showInt = show

padLeft :: Int -> String -> String
padLeft w s =
  if strLength s >= w then s else padLeft w (" " <> s)

-- Palavras de trança --------------------------------------------------------

type Word = Array Int

-- sigma_k vira "σk"; sigma_k^-1 vira "σk^-1" (copiável para a CLI).
showGen :: Int -> String
showGen g =
  if g > 0 then "σ" <> showInt g
  else "σ" <> showInt (0 - g) <> "^-1"

showWord :: Word -> String
showWord w =
  if null w then "e (trança trivial)"
  else joinWith " " (mapArr showGen w)

-- Forma compacta: "σ1σ2σ1" (fatores simples da forma normal).
showWordCompact :: Word -> String
showWordCompact w =
  if null w then "e"
  else joinWith "" (mapArr showGen w)

-- Analisa "1 2 -1", "1,2,-1", "s1 s2^-1" etc.
parseWord :: String -> Maybe Word
parseWord s =
  let
    limpo =
      strReplaceAll (strReplaceAll s "," " ") ";" " "
    tokens = filterArr (\t -> t /= "") (strSplit limpo " ")
    parsed = mapArr parseToken tokens
  in
    if anyArr (\m -> not (isJust m)) parsed then Nothing
    else Just (mapArr (fromMaybe 0) parsed)

parseToken :: String -> Maybe Int
parseToken tok0 =
  let
    tok =
      if strSlice tok0 0 1 == "s" || strSlice tok0 0 1 == "S" then
        strSlice tok0 1 (strLength tok0)
      else tok0
    invSuffix = strIndexOf tok "^-1"
    base =
      if invSuffix >= 0 then strSlice tok 0 invSuffix else tok
    n = parseIntOr base 999999
  in
    if n == 999999 || n == 0 then Nothing
    else if invSuffix >= 0 then Just (0 - absInt n)
    else Just n

validWord :: Int -> Word -> Boolean
validWord n w =
  n >= 2 && n <= 8
    && length w <= 80
    && allArr (\g -> absInt g >= 1 && absInt g < n) w

exponentSum :: Word -> Int
exponentSum w = sumInt (mapArr signInt w)

inverseWord :: Word -> Word
inverseWord w = mapArr (\g -> 0 - g) (arrReverse w)

powerWord :: Word -> Int -> Word
powerWord w k =
  if k <= 0 then []
  else w <> powerWord w (k - 1)

isPositive :: Word -> Boolean
isPositive w = allArr (\g -> g > 0) w

-- Permutações ---------------------------------------------------------------
-- Uma permutação é o Array dos rótulos dos cordões em cada posição,
-- depois da trança. sigma_i troca as posições i-1 e i (base 0).

type Perm = Array Int

identityPerm :: Int -> Perm
identityPerm n = range 0 (n - 1)

deltaPerm :: Int -> Perm
deltaPerm n = arrReverse (identityPerm n)

genPerm :: Int -> Int -> Perm
genPerm n i =
  mapArr
    ( \p ->
        if p == i - 1 then i
        else if p == i then i - 1
        else p
    )
    (identityPerm n)

swapAt :: Perm -> Int -> Perm
swapAt p i =
  mapArr
    ( \pos ->
        if pos == i then at p (i + 1)
        else if pos == i + 1 then at p i
        else at p pos
    )
    (range 0 (length p - 1))

permOfWord :: Int -> Word -> Perm
permOfWord n w = foldl (\p g -> swapAt p (absInt g - 1)) (identityPerm n) w

-- Composição: primeiro a trança de permutação p, depois a de q.
composePerm :: Perm -> Perm -> Perm
composePerm p q = mapArr (\i -> at p (at q i)) (range 0 (length p - 1))

inversePerm :: Perm -> Perm
inversePerm p =
  mapArr
    (\label -> headOr 0 (filterArr (\pos -> at p pos == label) (range 0 (length p - 1))))
    (range 0 (length p - 1))

-- Pares invertidos (a,b), a<b, com b antes de a: os pares de cordões
-- que se cruzam numa trança simples.
inversionPairs :: Perm -> Array (Array Int)
inversionPairs p =
  let
    n = length p
    pos = inversePerm p
  in
    concatMapArr
      ( \a ->
          mapArr (\b -> [ a, b ])
            (filterArr (\b -> at pos b < at pos a) (range (a + 1) (n - 1)))
      )
      (range 0 (n - 1))

permLength :: Perm -> Int
permLength p = length (inversionPairs p)

pairIn :: Array Int -> Array (Array Int) -> Boolean
pairIn par pares = anyArr (\q -> eqArrInt par q) pares

-- Encontro (meet) de duas tranças simples na ordem fraca: o maior
-- conjunto de inversões contido na interseção. Um conjunto S de pares
-- é conjunto de inversões sse, para a<c<b com (a,b) em S, vale
-- (a,c) em S ou (c,b) em S; podamos os pares que violam isso.
meetPerm :: Perm -> Perm -> Perm
meetPerm p q =
  let
    n = length p
    inter =
      filterArr (\par -> pairIn par (inversionPairs q)) (inversionPairs p)
    prune pares =
      let
        kept =
          filterArr
            ( \par ->
                let
                  a = at par 0
                  b = at par 1
                in
                  allArr
                    ( \c ->
                        pairIn [ a, c ] pares || pairIn [ c, b ] pares
                    )
                    (range (a + 1) (b - 1))
            )
            pares
      in
        if length kept == length pares then pares else prune kept
    s = prune inter
    -- posição de cada rótulo a: quantos rótulos vêm antes dele
    before a b =
      if a < b then not (pairIn [ a, b ] s)
      else pairIn [ b, a ] s
    posOf a =
      length (filterArr (\b -> b /= a && before b a) (range 0 (n - 1)))
  in
    mapArr
      (\pos -> headOr 0 (filterArr (\a -> posOf a == pos) (range 0 (n - 1))))
      (range 0 (n - 1))

-- Complemento de Garside: ∂(a) = a^-1 Δ.
complementPerm :: Perm -> Perm
complementPerm p =
  let
    n = length p
    pi = inversePerm p
  in
    mapArr (\i -> at pi (n - 1 - i)) (range 0 (n - 1))

-- Palavra reduzida (positiva) de uma trança simples.
simpleWord :: Perm -> Word
simpleWord p = arrReverse (sortSteps p)
  where
  sortSteps q =
    let
      descents =
        filterArr (\i -> at q i > at q (i + 1)) (range 0 (length q - 2))
    in
      if null descents then []
      else
        let
          i = at descents 0
        in
          arrCons (i + 1) (sortSteps (swapAt q i))

-- Forma normal de Garside ---------------------------------------------------
-- Delta^m A_1 ... A_r com A_i simples, A_i diferente de e e de
-- Delta, e fatoração left-weighted: ∂(A_i) ∧ A_{i+1} = e.

type NormalForm =
  { inf :: Int
  , factors :: Array Perm
  }

-- Fatoração left-weighted de uma palavra positiva: empilha cada
-- gerador como fator e repara pares vizinhos transferindo
-- g = ∂(A_j) ∧ A_{j+1} do fator da direita para o da esquerda.
-- Cada transferência diminui sum j*|A_j|, logo o reparo termina.
normalPositive :: Int -> Word -> Array Perm
normalPositive n w = foldl push [] w
  where
  push factors g = repair (arrSnoc factors (genPerm n g))
  repair factors =
    let
      fs = filterArr (\f -> not (eqArrInt f (identityPerm n))) factors
      bad =
        filterArr
          ( \j ->
              not
                ( eqArrInt
                    (meetPerm (complementPerm (at fs j)) (at fs (j + 1)))
                    (identityPerm n)
                )
          )
          (range 0 (length fs - 2))
    in
      if null bad then fs
      else
        let
          j = at bad 0
          g = meetPerm (complementPerm (at fs j)) (at fs (j + 1))
          fs' =
            mapArr
              ( \k ->
                  if k == j then composePerm (at fs j) g
                  else if k == j + 1 then
                    composePerm (inversePerm g) (at fs (j + 1))
                  else at fs k
              )
              (range 0 (length fs - 1))
        in
          repair fs'

-- Palavra qualquer -> Delta^m * (palavra positiva):
-- sigma_i^-1 = Delta^-1 * (Delta sigma_i^-1), e mover Delta^-1
-- para a esquerda conjuga cada sigma_j em sigma_{n-j}.
normalForm :: Int -> Word -> NormalForm
normalForm n w =
  let
    step acc g =
      if g > 0 then { inf: acc.inf, pos: arrSnoc acc.pos g }
      else
        let
          i = 0 - g
          s = composePerm (deltaPerm n) (genPerm n i)
        in
          { inf: acc.inf - 1
          , pos: mapArr (\j -> n - j) acc.pos <> simpleWord s
          }
    resultado = foldl step { inf: 0, pos: [] } w
    factors0 = normalPositive n resultado.pos
    strip inf factors =
      if null factors then { inf: inf, factors: factors }
      else if eqArrInt (at factors 0) (deltaPerm n) then
        strip (inf + 1) (tail factors)
      else { inf: inf, factors: factors }
  in
    strip resultado.inf factors0

eqNormal :: NormalForm -> NormalForm -> Boolean
eqNormal a b = a.inf == b.inf && eqArrArrInt a.factors b.factors

braidsEqual :: Int -> Word -> Word -> Boolean
braidsEqual n a b = eqNormal (normalForm n a) (normalForm n b)

showNormal :: NormalForm -> String
showNormal nf =
  let
    deltaPart =
      if nf.inf == 0 then ""
      else if nf.inf == 1 then "Δ"
      else "Δ^" <> showInt nf.inf
    factorParts =
      mapArr (\f -> "[" <> showWordCompact (simpleWord f) <> "]") nf.factors
    parts =
      (if deltaPart == "" then [] else [ deltaPart ]) <> factorParts
  in
    if null parts then "e"
    else joinWith " · " parts

-- Comprimento canônico r e ínfimo m; sup = m + r.
canonicalLength :: NormalForm -> Int
canonicalLength nf = length nf.factors

-- Fecho, componentes e enlace ----------------------------------------------
-- O fecho liga a ponta de baixo na posição i com a de cima na posição
-- i. As componentes são os ciclos de i -> posição final do cordão i.

closureCycles :: Int -> Word -> Array (Array Int)
closureCycles n w =
  let
    pos = inversePerm (permOfWord n w)
    go start current visited acc =
      if elemInt current visited then { visited: visited, cycle: acc }
      else go start (at pos current) (arrSnoc visited current) (arrSnoc acc current)
    build i visited cycles =
      if i >= n then cycles
      else if elemInt i visited then build (i + 1) visited cycles
      else
        let
          r = go i i visited []
        in
          build (i + 1) r.visited (arrSnoc cycles r.cycle)
  in
    build 0 [] []

closureComponents :: Int -> Word -> Int
closureComponents n w = length (closureCycles n w)

isPure :: Int -> Word -> Boolean
isPure n w = eqArrInt (permOfWord n w) (identityPerm n)

type Crossing = { a :: Int, b :: Int, sign :: Int }

crossings :: Int -> Word -> Array Crossing
crossings n w =
  let
    step acc g =
      let
        i = absInt g - 1
        a = at acc.labels i
        b = at acc.labels (i + 1)
      in
        { labels: swapAt acc.labels i
        , list: arrSnoc acc.list { a: a, b: b, sign: signInt g }
        }
  in
    (foldl step { labels: identityPerm n, list: [] } w).list

-- Matriz do dobro do enlace: entrada (a,b) = soma dos sinais dos
-- cruzamentos entre os cordões a e b. Numa trança pura isso é
-- 2 * lk(a,b); no fecho, lk entre componentes é metade da soma dos
-- sinais dos cruzamentos entre elas.
doubledLinking :: Int -> Word -> Array (Array Int)
doubledLinking n w =
  let
    cs = crossings n w
    entry a b =
      sumInt
        ( mapArr
            (\c -> c.sign)
            ( filterArr
                (\c -> (c.a == a && c.b == b) || (c.a == b && c.b == a))
                cs
            )
        )
  in
    mapArr (\a -> mapArr (\b -> if a == b then 0 else entry a b) (range 0 (n - 1)))
      (range 0 (n - 1))

showHalf :: Int -> String
showHalf doubled =
  if doubled `mod` 2 == 0 then showInt (doubled / 2)
  else
    (if doubled < 0 then "-" else "")
      <> showInt (absInt doubled / 2)
      <> ".5"

showLinkingMatrix :: Int -> Word -> String
showLinkingMatrix n w =
  let
    m = doubledLinking n w
    row a =
      "  lk(" <> showInt (a + 1) <> ",·) = ["
        <> joinWith ", "
            (mapArr (\b -> padLeft 3 (showHalf (at (at m a) b))) (range 0 (n - 1)))
        <> "]"
  in
    joinWith "\n" (mapArr row (range 0 (n - 1)))

componentOf :: Int -> Word -> Array Int
componentOf n w =
  let
    cycles = closureCycles n w
    findCycle label =
      headOr 0
        ( filterArr
            (\ci -> elemInt label (at cycles ci))
            (range 0 (length cycles - 1))
        )
  in
    mapArr findCycle (range 0 (n - 1))

-- Enlace entre as componentes do fecho (dobrado).
doubledComponentLinking :: Int -> Word -> Array (Array Int)
doubledComponentLinking n w =
  let
    comp = componentOf n w
    cnum = closureComponents n w
    cs = crossings n w
    entry x y =
      sumInt
        ( mapArr
            (\c -> c.sign)
            ( filterArr
                ( \c ->
                    (at comp c.a == x && at comp c.b == y)
                      || (at comp c.a == y && at comp c.b == x)
                )
                cs
            )
        )
  in
    mapArr
      (\x -> mapArr (\y -> if x == y then 0 else entry x y) (range 0 (cnum - 1)))
      (range 0 (cnum - 1))

-- Gênero da superfície de Seifert canônica de uma trança positiva:
-- chi = n - expoente (discos menos faixas) e
-- g = (2 - chi - componentes) / 2.
seifertGenusPositive :: Int -> Word -> Int
seifertGenusPositive n w =
  (2 - n + exponentSum w - closureComponents n w) / 2

-- Polinômios de Laurent -----------------------------------------------------

type Term = { exp :: Int, coef :: Int }

type Poly = Array Term

polyNormalize :: Poly -> Poly
polyNormalize terms =
  let
    sorted = sortTerms (filterArr (\t -> t.coef /= 0) terms)
    merge ts =
      if length ts < 2 then ts
      else
        let
          a = at ts 0
          b = at ts 1
        in
          if a.exp == b.exp then
            merge (arrCons { exp: a.exp, coef: a.coef + b.coef } (arrSlice ts 2 (length ts)))
          else arrCons a (merge (tail ts))
  in
    filterArr (\t -> t.coef /= 0) (merge sorted)

sortTerms :: Poly -> Poly
sortTerms ts =
  if length ts < 2 then ts
  else
    let
      pivot = at ts 0
      rest = tail ts
      menores = filterArr (\t -> t.exp < pivot.exp) rest
      maiores = filterArr (\t -> t.exp >= pivot.exp) rest
    in
      sortTerms menores <> [ pivot ] <> sortTerms maiores

polyZero :: Poly
polyZero = []

polyOne :: Poly
polyOne = [ { exp: 0, coef: 1 } ]

polyConst :: Int -> Poly
polyConst c = polyNormalize [ { exp: 0, coef: c } ]

polyT :: Int -> Poly
polyT e = [ { exp: e, coef: 1 } ]

polyAdd :: Poly -> Poly -> Poly
polyAdd a b = polyNormalize (a <> b)

polyNeg :: Poly -> Poly
polyNeg a = mapArr (\t -> { exp: t.exp, coef: 0 - t.coef }) a

polySub :: Poly -> Poly -> Poly
polySub a b = polyAdd a (polyNeg b)

polyMul :: Poly -> Poly -> Poly
polyMul a b =
  polyNormalize
    ( concatMapArr
        (\x -> mapArr (\y -> { exp: x.exp + y.exp, coef: x.coef * y.coef }) b)
        a
    )

polyShift :: Int -> Poly -> Poly
polyShift k a = mapArr (\t -> { exp: t.exp + k, coef: t.coef }) a

polyScale :: Int -> Poly -> Poly
polyScale c a = polyNormalize (mapArr (\t -> { exp: t.exp, coef: c * t.coef }) a)

eqPoly :: Poly -> Poly -> Boolean
eqPoly a b =
  let
    x = polyNormalize a
    y = polyNormalize b
  in
    if length x /= length y then false
    else
      allArr
        (\i -> (at x i).exp == (at y i).exp && (at x i).coef == (at y i).coef)
        (range 0 (length x - 1))

polyEval :: Poly -> Int -> Int
polyEval p t =
  sumInt
    ( mapArr
        ( \term ->
            term.coef
              * ( if term.exp >= 0 then powInt t term.exp
                  else 0
                )
        )
        p
    )

-- Avaliação em t = -1 de um polinômio de Laurent (sem frações).
polyEvalMinusOne :: Poly -> Int
polyEvalMinusOne p =
  sumInt
    (mapArr (\term -> term.coef * (if absInt term.exp `mod` 2 == 0 then 1 else 0 - 1)) p)

showPoly :: Poly -> String
showPoly p0 =
  let
    p = arrReverse (polyNormalize p0)
    termStr t =
      let
        c = absInt t.coef
        coefPart =
          if t.exp == 0 then showInt c
          else if c == 1 then ""
          else showInt c
        varPart =
          if t.exp == 0 then ""
          else if t.exp == 1 then "t"
          else "t^" <> showInt t.exp
      in
        coefPart <> varPart
    go i =
      if i >= length p then ""
      else
        let
          t = at p i
          sep =
            if i == 0 then (if t.coef < 0 then "-" else "")
            else if t.coef < 0 then " - "
            else " + "
        in
          sep <> termStr t <> go (i + 1)
  in
    if null p then "0" else go 0

-- Burau reduzida ------------------------------------------------------------
-- Matrizes (n-1) x (n-1) sobre Z[t, t^-1]. Convenção:
--   sigma_1     -> bloco [[-t, 1], [0, 1]] no canto superior;
--   sigma_{n-1} -> bloco [[1, 0], [t, -t]] no canto inferior;
--   sigma_i     -> bloco [[1,0,0],[t,-t,1],[0,0,1]] centrado em i-1.
-- Para n = 2, sigma_1 -> [-t]. Os inversos são as matrizes inversas
-- explícitas (com t^-1), conferidas nos testes.

type Matrix = Array (Array Poly)

identityMatrix :: Int -> Matrix
identityMatrix m =
  mapArr
    (\r -> mapArr (\c -> if r == c then polyOne else polyZero) (range 0 (m - 1)))
    (range 0 (m - 1))

matrixMul :: Matrix -> Matrix -> Matrix
matrixMul a b =
  let
    m = length a
    entry r c =
      foldl polyAdd polyZero
        (mapArr (\k -> polyMul (at (at a r) k) (at (at b k) c)) (range 0 (m - 1)))
  in
    mapArr (\r -> mapArr (\c -> entry r c) (range 0 (m - 1))) (range 0 (m - 1))

eqMatrix :: Matrix -> Matrix -> Boolean
eqMatrix a b =
  if length a /= length b then false
  else
    allArr
      ( \r ->
          allArr (\c -> eqPoly (at (at a r) c) (at (at b r) c)) (range 0 (length a - 1))
      )
      (range 0 (length a - 1))

burauGenEntry :: Int -> Int -> Int -> Int -> Int -> Poly
burauGenEntry n i sign r c =
  let
    m = n - 1
    t = polyT 1
    tInv = polyT (0 - 1)
    negT = polyScale (0 - 1) t
    negTInv = polyScale (0 - 1) tInv
  in
    if n == 2 then (if sign > 0 then negT else negTInv)
    else if i == 1 then
      if r == 0 && c == 0 then (if sign > 0 then negT else negTInv)
      else if r == 0 && c == 1 then (if sign > 0 then polyOne else tInv)
      else if r == c then polyOne
      else polyZero
    else if i == n - 1 then
      if r == m - 1 && c == m - 2 then (if sign > 0 then t else polyOne)
      else if r == m - 1 && c == m - 1 then (if sign > 0 then negT else negTInv)
      else if r == c then polyOne
      else polyZero
    else
      let
        mid = i - 1
      in
        if r == mid && c == mid - 1 then (if sign > 0 then t else polyOne)
        else if r == mid && c == mid then (if sign > 0 then negT else negTInv)
        else if r == mid && c == mid + 1 then (if sign > 0 then polyOne else tInv)
        else if r == c then polyOne
        else polyZero

burauGen :: Int -> Int -> Matrix
burauGen n g =
  let
    m = n - 1
  in
    mapArr
      (\r -> mapArr (\c -> burauGenEntry n (absInt g) (signInt g) r c) (range 0 (m - 1)))
      (range 0 (m - 1))

burau :: Int -> Word -> Matrix
burau n w = foldl (\acc g -> matrixMul acc (burauGen n g)) (identityMatrix (n - 1)) w

showMatrix :: Matrix -> String
showMatrix mat =
  joinWith "\n"
    ( mapArr
        ( \row ->
            "  [ " <> joinWith " , " (mapArr showPoly row) <> " ]"
        )
        mat
    )

-- Determinante por expansão em permutações (matrizes pequenas).
permutationsOf :: Array Int -> Array (Array Int)
permutationsOf xs =
  if null xs then [ [] ]
  else
    concatMapArr
      ( \i ->
          let
            x = at xs i
            rest = arrSlice xs 0 i <> arrSlice xs (i + 1) (length xs)
          in
            mapArr (\p -> arrCons x p) (permutationsOf rest)
      )
      (range 0 (length xs - 1))

permSign :: Array Int -> Int
permSign p =
  let
    inv =
      length
        ( concatMapArr
            ( \i ->
                filterArr (\j -> at p i > at p j) (range (i + 1) (length p - 1))
            )
            (range 0 (length p - 1))
        )
  in
    if inv `mod` 2 == 0 then 1 else 0 - 1

detPoly :: Matrix -> Poly
detPoly mat =
  let
    m = length mat
    termFor p =
      polyScale (permSign p)
        ( foldl polyMul polyOne
            (mapArr (\r -> at (at mat r) (at p r)) (range 0 (m - 1)))
        )
  in
    foldl polyAdd polyZero (mapArr termFor (permutationsOf (range 0 (m - 1))))

-- Polinômio de Alexander do fecho (quando é um nó):
--   Delta(t) ~ det(I - Burau_red(beta)) / (1 + t + ... + t^(n-1))
-- normalizado simétrico, com Delta(1) = 1.
alexander :: Int -> Word -> Maybe Poly
alexander n w =
  if closureComponents n w /= 1 then Nothing
  else
    let
      m = n - 1
      b = burau n w
      iMinusB =
        mapArr
          ( \r ->
              mapArr
                (\c -> polySub (if r == c then polyOne else polyZero) (at (at b r) c))
                (range 0 (m - 1))
          )
          (range 0 (m - 1))
      det = polyNormalize (detPoly iMinusB)
      minExp = if null det then 0 else (at det 0).exp
      shifted = polyShift (0 - minExp) det
      divisor = mapArr (\e -> { exp: e, coef: 1 }) (range 0 (n - 1))
      divided = polyDivide shifted divisor
    in
      case divided of
        Nothing -> Nothing
        Just q -> Just (normalizeAlexander (polyShift minExp q))

-- Divisão exata de polinômios ordinários (expoentes >= 0).
polyDivide :: Poly -> Poly -> Maybe Poly
polyDivide num den =
  let
    go resto quociente =
      let
        r = polyNormalize resto
        d = polyNormalize den
      in
        if null r then Just quociente
        else
          let
            rTop = at r (length r - 1)
            dTop = at d (length d - 1)
          in
            if rTop.exp < dTop.exp then Nothing
            else if rTop.coef `mod` dTop.coef /= 0 then Nothing
            else
              let
                termo =
                  { exp: rTop.exp - dTop.exp
                  , coef: rTop.coef / dTop.coef
                  }
                subtraendo = polyMul [ termo ] d
              in
                go (polySub r subtraendo) (polyAdd quociente [ termo ])
  in
    go num polyZero

normalizeAlexander :: Poly -> Poly
normalizeAlexander p0 =
  let
    p = polyNormalize p0
  in
    if null p then p
    else
      let
        lo = (at p 0).exp
        hi = (at p (length p - 1)).exp
        -- desloca para expoentes simétricos em torno de 0
        shift = 0 - (lo + hi) / 2
        q = polyShift shift p
        valorEm1 = sumInt (mapArr (\t -> t.coef) q)
      in
        if valorEm1 < 0 then polyNeg q else q

knotDeterminant :: Int -> Word -> Maybe Int
knotDeterminant n w = case alexander n w of
  Nothing -> Nothing
  Just p -> Just (absInt (polyEvalMinusOne p))

-- Ação de Artin sobre o grupo livre ----------------------------------------
-- sigma_i: x_i -> x_i x_{i+1} x_i^-1, x_{i+1} -> x_i, x_j -> x_j.
-- sigma_i^-1: x_i -> x_{i+1}, x_{i+1} -> x_{i+1}^-1 x_i x_{i+1}.
-- Palavras do grupo livre: inteiros com sinal, reduzidas por cancelamento.

reduceFree :: Word -> Word
reduceFree w =
  foldl
    ( \acc g ->
        if not (null acc) && lastOr 0 acc == 0 - g then init acc
        else arrSnoc acc g
    )
    []
    w

artinGenImage :: Int -> Int -> Word
artinGenImage g j =
  let
    i = absInt g
  in
    if g > 0 then
      if j == i then [ i, i + 1, 0 - i ]
      else if j == i + 1 then [ i ]
      else [ j ]
    else if j == i then [ i + 1 ]
    else if j == i + 1 then [ 0 - (i + 1), i, i + 1 ]
    else [ j ]

artinApplyGen :: Int -> Word -> Word
artinApplyGen g w =
  reduceFree
    ( concatMapArr
        ( \x ->
            if x > 0 then artinGenImage g x
            else inverseWord (artinGenImage g (0 - x))
        )
        w
    )

artinApply :: Word -> Word -> Word
artinApply braid freeWord =
  foldl (\acc g -> artinApplyGen g acc) freeWord braid

showFreeWord :: Word -> String
showFreeWord w =
  if null w then "e"
  else
    joinWith " "
      ( mapArr
          (\x -> if x > 0 then "x" <> showInt x else "x" <> showInt (0 - x) <> "^-1")
          w
      )

-- Textos das seções ---------------------------------------------------------

slogan :: String
slogan = "Cordões que não se soltam"

boolPt :: Boolean -> String
boolPt true = "sim"
boolPt false = "não"

relacoesText :: Unit -> String
relacoesText _ =
  joinWith "\n"
    [ "NÓ 1 — O grupo de tranças B_n e as relações de Artin"
    , "Geradores: σ1, ..., σ(n-1); σi cruza o cordão i por cima do i+1."
    , "Relação de trança: σ1 σ2 σ1 = σ2 σ1 σ2 (em B3)"
    , "  forma normal da esquerda: " <> showNormal (normalForm 3 [ 1, 2, 1 ])
    , "  forma normal da direita:  " <> showNormal (normalForm 3 [ 2, 1, 2 ])
    , "  são a mesma trança? " <> boolPt (braidsEqual 3 [ 1, 2, 1 ] [ 2, 1, 2 ])
    , "Comutação distante: σ1 σ3 = σ3 σ1 (em B4)? "
        <> boolPt (braidsEqual 4 [ 1, 3 ] [ 3, 1 ])
    , "Mas σ1 σ2 ≠ σ2 σ1 (em B3)? "
        <> boolPt (not (braidsEqual 3 [ 1, 2 ] [ 2, 1 ]))
    , "Δ = σ1 σ2 σ1 é a meia-volta; Δ^2 = (σ1 σ2)^3 é a volta inteira,"
    , "  central em B3: comuta com σ1? "
        <> boolPt (braidsEqual 3 ([ 1, 2, 1, 2, 1, 2 ] <> [ 1 ]) ([ 1 ] <> [ 1, 2, 1, 2, 1, 2 ]))
    ]

normalText :: Int -> Word -> String
normalText n w =
  let
    nf = normalForm n w
  in
    joinWith "\n"
      [ "Trança em B" <> showInt n <> ": " <> showWord w
      , "Forma normal de Garside: " <> showNormal nf
      , "  ínfimo m = " <> showInt nf.inf
          <> ", comprimento canônico r = " <> showInt (canonicalLength nf)
          <> ", sup = m + r = " <> showInt (nf.inf + canonicalLength nf)
      , "  permutação (rótulo em cada posição): ["
          <> joinWith ", " (mapArr (\x -> showInt (x + 1)) (permOfWord n w))
          <> "]"
      , "  soma de expoentes: " <> showInt (exponentSum w)
          <> " · pura? " <> boolPt (isPure n w)
      ]

normalExemplosText :: Unit -> String
normalExemplosText _ =
  joinWith "\n"
    [ "NÓ 2 — Forma normal de Garside Δ^m A1 ··· Ar"
    , "Cada Ai é simples (trança de permutação) e a fatoração é"
    , "left-weighted; ela decide igualdade: duas palavras são a mesma"
    , "trança se, e somente se, têm a mesma forma normal."
    , "  σ1 σ2^-1 σ1 σ2^-1 em B3: "
        <> showNormal (normalForm 3 [ 1, -2, 1, -2 ])
    , "  σ1^-1 em B3: " <> showNormal (normalForm 3 [ -1 ])
    , "  (σ1 σ2)^3 em B3: " <> showNormal (normalForm 3 [ 1, 2, 1, 2, 1, 2 ])
        <> " (a volta inteira)"
    , "  σ2 σ1^2 σ2^-1 em B3: "
        <> showNormal (normalForm 3 [ 2, 1, 1, -2 ])
    , "  palavra vazia: " <> showNormal (normalForm 3 [])
    ]

burauText :: Int -> Word -> String
burauText n w =
  joinWith "\n"
    [ "Burau reduzida de " <> showWord w <> " em B" <> showInt n <> ":"
    , showMatrix (burau n w)
    , "  det = " <> showPoly (detPoly (burau n w))
        <> " = (-t)^" <> showInt (exponentSum w)
    ]

burauExemplosText :: Unit -> String
burauExemplosText _ =
  joinWith "\n"
    [ "NÓ 3 — Representação de Burau reduzida (B3)"
    , "σ1 -> [[-t, 1], [0, 1]] e σ2 -> [[1, 0], [t, -t]];"
    , "a relação de Artin vira igualdade de matrizes:"
    , "  Burau(σ1 σ2 σ1) = Burau(σ2 σ1 σ2)? "
        <> boolPt (eqMatrix (burau 3 [ 1, 2, 1 ]) (burau 3 [ 2, 1, 2 ]))
    , burauText 3 [ 1, 2 ]
    , burauText 3 [ 1, 2, 1, 2, 1, 2 ]
    , "  (a volta inteira age como t^3 vezes a identidade)"
    ]

fechoText :: Int -> Word -> String
fechoText n w =
  let
    comps = closureComponents n w
    alex = alexander n w
    alexLine = case alex of
      Nothing ->
        "  polinômio de Alexander: — (o fecho tem "
          <> showInt comps <> " componentes; é um enlace, não um nó)"
      Just p ->
        "  polinômio de Alexander: Δ(t) = " <> showPoly p
          <> " · determinante do nó: "
          <> showInt (fromMaybe 0 (knotDeterminant n w))
    genusLine =
      if isPositive w then
        [ "  gênero da superfície de Seifert da trança positiva: "
            <> showInt (seifertGenusPositive n w)
        ]
      else []
  in
    joinWith "\n"
      ( [ "Fecho de " <> showWord w <> " em B" <> showInt n <> ":"
        , "  componentes: " <> showInt comps
            <> " · soma de expoentes (writhe): " <> showInt (exponentSum w)
        , alexLine
        ]
          <> genusLine
      )

fechoExemplosText :: Unit -> String
fechoExemplosText _ =
  joinWith "\n"
    [ "NÓ 4 — O fecho: de tranças a nós (teorema de Alexander)"
    , fechoText 2 [ 1, 1, 1 ]
    , "  (o trevo: σ1^3 fechado)"
    , fechoText 3 [ 1, 2, 1, 2 ]
    , "  (o mesmo trevo, como (σ1 σ2)^2 em B3)"
    , fechoText 3 [ 1, -2, 1, -2 ]
    , "  (o nó figura-oito: (σ1 σ2^-1)^2, anfiquiral)"
    , fechoText 3 [ 1, -2 ]
    , "  (o nó trivial)"
    , fechoText 3 (powerWord [ 1, 2 ] 5)
    , "  (o nó tórico T(3,5): (σ1 σ2)^5)"
    , fechoText 2 [ 1, 1 ]
    , "  (o enlace de Hopf: 2 componentes, enlace 1)"
    ]

enlaceText :: Int -> Word -> String
enlaceText n w =
  joinWith "\n"
    [ "Trança " <> showWord w <> " em B" <> showInt n
        <> " · pura? " <> boolPt (isPure n w)
    , "Matriz de enlace lk(a,b) entre cordões:"
    , showLinkingMatrix n w
    ]

enlaceExemplosText :: Unit -> String
enlaceExemplosText _ =
  joinWith "\n"
    [ "NÓ 5 — Tranças puras e números de enlace"
    , "Numa trança pura cada cordão volta ao seu lugar; lk(a,b) conta"
    , "quantas vezes a gira em torno de b (metade da soma dos sinais)."
    , enlaceText 3 [ 1, 1 ]
    , "  (A12 = σ1^2: lk(1,2) = 1)"
    , enlaceText 3 [ 2, 1, 1, -2 ]
    , "  (A13 = σ2 σ1^2 σ2^-1: lk(1,3) = 1)"
    , enlaceText 3 [ 1, 2, 1, 2, 1, 2 ]
    , "  (a volta inteira: cada par se enlaça uma vez)"
    ]

artinText :: Int -> Word -> String
artinText n w =
  joinWith "\n"
    ( [ "Ação de Artin de " <> showWord w <> " sobre F" <> showInt n <> ":"
      ]
        <> mapArr
            ( \j ->
                "  x" <> showInt j <> " -> "
                  <> showFreeWord (artinApply w [ j ])
            )
            (range 1 n)
        <> [ "  produto x1···x" <> showInt n <> " é preservado: "
              <> showFreeWord (artinApply w (range 1 n))
          ]
    )

markovText :: Unit -> String
markovText _ =
  joinWith "\n"
    [ "NÓ 6 — Markov: quando dois fechos são o mesmo nó"
    , "Conjugação e estabilização não mudam o fecho. Exemplo:"
    , "  σ1^3 em B2 e σ1^3 σ2 em B3 (estabilização) fecham no trevo:"
    , "  Δ(t) de σ1^3 σ2 = "
        <> showPoly (fromMaybe polyZero (alexander 3 [ 1, 1, 1, 2 ]))
    , "  conjugado do figura-oito, σ1 (σ1 σ2^-1)^2 σ1^-1: Δ(t) = "
        <> showPoly
            (fromMaybe polyZero (alexander 3 ([ 1 ] <> [ 1, -2, 1, -2 ] <> [ -1 ])))
    , artinText 3 [ 1 ]
    , "Ressalvas: Burau é fiel em B3, desconhecida em B4 e não fiel"
    , "para n >= 5 (Bigelow); Alexander não distingue todos os nós;"
    , "a forma normal decide igualdade de tranças, não de fechos."
    ]

-- Os textos grandes são funções de Unit para não serem avaliados
-- em toda invocação (valores de topo em PureScript são eager).
demoText :: Unit -> String
demoText _ =
  joinWith "\n"
    [ "ARA 386 — Teoria das tranças em PureScript"
    , slogan
    , "Macramê sobre a mesa de madeira: três cordões, etiquetas à mão."
    , ""
    , relacoesText unit
    , ""
    , normalExemplosText unit
    , ""
    , burauExemplosText unit
    , ""
    , fechoExemplosText unit
    , ""
    , enlaceExemplosText unit
    , ""
    , markovText unit
    ]

ajudaText :: Unit -> String
ajudaText _ =
  joinWith "\n"
    [ "ARA 386 — Teoria das tranças em PureScript"
    , slogan
    , ""
    , "Uso: ./bin/ara386 <comando> [n] [palavra]"
    , "A palavra é uma lista de inteiros: k = σk, -k = σk^-1"
    , "(ex.: \"1 2 -1\" ou 1 2 -1). n vai de 2 a 8."
    , ""
    , "Comandos:"
    , "  --version          ARA 386 1.0.0"
    , "  demo               demonstração determinística completa"
    , "  relacoes           relações de Artin e a meia-volta Δ"
    , "  normal [n] [palavra]   forma normal de Garside"
    , "  burau [n] [palavra]    matriz de Burau reduzida"
    , "  fecho [n] [palavra]    componentes, Alexander, determinante"
    , "  enlace [n] [palavra]   trança pura e matriz de enlace"
    , "  artin [n] [palavra]    ação de Artin sobre o grupo livre"
    , "  grafico            SVG do diagrama σ1σ2σ1 = σ2σ1σ2 (stdout)"
    , "  pagina             página HTML do macramê (stdout)"
    , "  api <rota> [n] [palavra]"
    , "                     JSON: resumo, relacoes, normal, burau,"
    , "                     fecho, enlace"
    , "  testes             verificações internas em PureScript"
    , "  ajuda              esta ajuda"
    , ""
    , "Web: make serve sobe http://127.0.0.1:3860"
    ]

-- Gráfico SVG ---------------------------------------------------------------
-- Mesa de madeira, dois cartões de papel creme com os diagramas de
-- σ1σ2σ1 e σ2σ1σ2 desenhados cordão a cordão pelo núcleo, etiquetas
-- de papelão escritas à mão. Sem gradiente, sem brilho.

cordColors :: Array String
cordColors = [ "#b33a3a", "#1f7a6d", "#d9a441" ]

fmt1 :: Number -> String
fmt1 x = formatFixed x 1

-- Posição (0..n-1) do cordão `label` depois de cada gerador.
labelPositions :: Int -> Word -> Int -> Array Int
labelPositions n w label =
  let
    step acc g =
      let
        labels = swapAt acc.labels (absInt g - 1)
        pos =
          headOr 0
            (filterArr (\p -> at labels p == label) (range 0 (n - 1)))
      in
        { labels: labels, positions: arrSnoc acc.positions pos }
    start =
      headOr 0
        (filterArr (\p -> at (identityPerm n) p == label) (range 0 (n - 1)))
  in
    (foldl step { labels: identityPerm n, positions: [ start ] } w).positions

braidPanel :: Number -> String -> Word -> String
braidPanel cx titulo w =
  let
    n = 3
    top = 150.0
    altura = 170.0
    passos = length w
    passoY = altura / intToNumber passos
    xOf pos = cx + intToNumber (pos - 1) * 72.0
    yOf s = top + intToNumber s * passoY
    pontos label =
      let
        ps = labelPositions n w label
      in
        joinWith " "
          ( mapArr
              ( \s ->
                  fmt1 (xOf (at ps s)) <> "," <> fmt1 (yOf s)
              )
              (range 0 passos)
          )
    cordao label largura cor =
      "<polyline points=\"" <> pontos label
        <> "\" fill=\"none\" stroke=\"" <> cor
        <> "\" stroke-width=\"" <> showInt largura
        <> "\" stroke-linecap=\"round\" stroke-linejoin=\"round\"/>"
    contornos = joinWith "" (mapArr (\l -> cordao l 13 "#3a2a1a") (range 0 2))
    cores =
      joinWith ""
        (mapArr (\l -> cordao l 8 (at cordColors l)) (range 0 2))
    -- Redesenha o trecho que passa por cima em cada cruzamento,
    -- abrindo a falha no cordão que passa por baixo.
    porCima s =
      let
        g = at w s
        i = absInt g - 1
        labelsAntes = permOfWord n (arrSlice w 0 s)
        -- sigma_i: o cordão da esquerda passa por cima;
        -- sigma_i^-1: o da direita passa por cima.
        posCima = if g > 0 then i else i + 1
        posBaixo = if g > 0 then i + 1 else i
        label = at labelsAntes posCima
        x1 = xOf posCima
        x2 = xOf posBaixo
        y1 = yOf s
        y2 = yOf (s + 1)
        trecho largura cor =
          "<line x1=\"" <> fmt1 x1 <> "\" y1=\"" <> fmt1 y1
            <> "\" x2=\"" <> fmt1 x2 <> "\" y2=\"" <> fmt1 y2
            <> "\" stroke=\"" <> cor <> "\" stroke-width=\""
            <> showInt largura <> "\" stroke-linecap=\"round\"/>"
      in
        trecho 13 "#3a2a1a" <> trecho 8 (at cordColors label)
    cruzamentos = joinWith "" (mapArr porCima (range 0 (passos - 1)))
    pinos =
      joinWith ""
        ( mapArr
            ( \pos ->
                "<circle cx=\"" <> fmt1 (xOf pos) <> "\" cy=\""
                  <> fmt1 (top - 14.0)
                  <> "\" r=\"6\" fill=\"#5d3d22\"/>"
                  <> "<circle cx=\"" <> fmt1 (xOf pos) <> "\" cy=\""
                  <> fmt1 (top + altura + 14.0)
                  <> "\" r=\"6\" fill=\"#5d3d22\"/>"
            )
            (range 0 2)
        )
  in
    "<rect x=\"" <> fmt1 (cx - 165.0)
      <> "\" y=\"92\" width=\"330\" height=\"300\" fill=\"#f6ecd7\" "
      <> "stroke=\"#5d3d22\" stroke-width=\"2\"/>"
      <> "<text x=\"" <> fmt1 cx
      <> "\" y=\"122\" text-anchor=\"middle\" "
      <> "font-family=\"Georgia,serif\" font-size=\"21\" fill=\"#3a2a1a\">"
      <> titulo <> "</text>"
      <> pinos <> contornos <> cores <> cruzamentos

graficoSvg :: Unit -> String
graficoSvg _ =
  let
    tabuas =
      joinWith ""
        ( mapArr
            ( \i ->
                "<rect x=\"0\" y=\"" <> showInt (i * 58)
                  <> "\" width=\"820\" height=\"58\" fill=\""
                  <> (if i `mod` 2 == 0 then "#96653a" else "#a27145")
                  <> "\"/>"
                  <> "<line x1=\"0\" y1=\"" <> showInt (i * 58)
                  <> "\" x2=\"820\" y2=\"" <> showInt (i * 58)
                  <> "\" stroke=\"#6e4825\" stroke-width=\"2\"/>"
            )
            (range 0 7)
        )
  in
    joinWith "\n"
      [ "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"820\" height=\"460\" viewBox=\"0 0 820 460\">"
      , tabuas
      , "<rect x=\"235\" y=\"18\" width=\"350\" height=\"52\" fill=\"#f6ecd7\" stroke=\"#5d3d22\" stroke-width=\"2\" transform=\"rotate(-1 410 44)\"/>"
      , "<text x=\"410\" y=\"52\" text-anchor=\"middle\" font-family=\"Georgia,serif\" font-size=\"24\" fill=\"#3a2a1a\">σ1σ2σ1 = σ2σ1σ2</text>"
      , braidPanel 215.0 "σ1 σ2 σ1" [ 1, 2, 1 ]
      , braidPanel 605.0 "σ2 σ1 σ2" [ 2, 1, 2 ]
      , "<text x=\"410\" y=\"248\" text-anchor=\"middle\" font-family=\"Georgia,serif\" font-size=\"34\" fill=\"#f6ecd7\">=</text>"
      , "<rect x=\"250\" y=\"404\" width=\"320\" height=\"40\" fill=\"#f6ecd7\" stroke=\"#5d3d22\" stroke-width=\"2\" transform=\"rotate(1 410 424)\"/>"
      , "<text x=\"410\" y=\"430\" text-anchor=\"middle\" font-family=\"Georgia,serif\" font-size=\"17\" fill=\"#3a2a1a\">mesma trança: forma normal "
          <> showNormal (normalForm 3 [ 1, 2, 1 ]) <> " (a meia-volta)</text>"
      , "</svg>"
      ]
      <> "\n"

-- Página HTML ---------------------------------------------------------------
-- Macramê sobre mesa de madeira: tábuas, cartão de papel creme,
-- cordões coloridos no topo, etiquetas escritas à mão.

paginaHtml :: Unit -> String
paginaHtml _ =
  joinWith "\n"
    [ "<!DOCTYPE html>"
    , "<html lang=\"pt-BR\">"
    , "<head><meta charset=\"utf-8\">"
    , "<title>ARA 386 — Teoria das tranças</title>"
    , "<style>"
    , "body{background:#8a5a33;margin:0;font-family:Georgia,serif;color:#3a2a1a}"
    , ".mesa{max-width:860px;margin:0 auto;padding:28px 18px 40px}"
    , ".tabua{height:14px;background:#6e4825;margin:0 -18px}"
    , ".cartao{background:#f6ecd7;border:2px solid #5d3d22;padding:26px 34px 30px}"
    , ".cordoes{display:flex;gap:6px;margin-bottom:18px}"
    , ".cordao{height:10px;flex:1;border-radius:5px}"
    , "h1{font-size:40px;margin:6px 0 2px}"
    , "h2{font-size:22px;border-bottom:2px solid #b33a3a;padding-bottom:4px;margin-top:28px}"
    , ".slogan{font-style:italic;font-size:19px;color:#7a4a21}"
    , ".etiqueta{display:inline-block;background:#fff8e6;border:1px dashed #5d3d22;padding:3px 12px;transform:rotate(-2deg);font-family:'Segoe Print','Comic Sans MS',cursive;font-size:15px}"
    , "table{border-collapse:collapse;width:100%}"
    , "td,th{border:1px solid #c9b18c;padding:7px 10px;text-align:left}"
    , "th{background:#efe0c2}"
    , "code{background:#efe0c2;padding:1px 6px}"
    , "a{color:#1f7a6d}"
    , "</style></head><body><div class=\"mesa\">"
    , "<div class=\"tabua\"></div>"
    , "<div class=\"cartao\">"
    , "<div class=\"cordoes\"><div class=\"cordao\" style=\"background:#b33a3a\"></div><div class=\"cordao\" style=\"background:#1f7a6d\"></div><div class=\"cordao\" style=\"background:#d9a441\"></div><div class=\"cordao\" style=\"background:#7a4a8c\"></div></div>"
    , "<span class=\"etiqueta\">nó nº 386 · feito à mão</span>"
    , "<h1>ARA 386 — Teoria das tranças</h1>"
    , "<p class=\"slogan\">" <> slogan <> "</p>"
    , "<p>O grupo de tranças B<sub>n</sub> com os geradores de Artin "
        <> "σ<sub>1</sub>, …, σ<sub>n−1</sub>, a forma normal de Garside "
        <> "que decide igualdade, a representação de Burau e o fecho "
        <> "que transforma tranças em nós. Núcleo em <b>PureScript</b>, "
        <> "sem pacotes externos.</p>"
    , "<h2>Na mesa de trabalho</h2>"
    , "<table><tr><th>Peça</th><th>Resultado</th></tr>"
    , "<tr><td>σ1σ2σ1 = σ2σ1σ2</td><td>forma normal "
        <> showNormal (normalForm 3 [ 1, 2, 1 ]) <> " dos dois lados</td></tr>"
    , "<tr><td>fecho de σ1³ (B2)</td><td>trevo, Δ(t) = "
        <> showPoly (fromMaybe polyZero (alexander 2 [ 1, 1, 1 ])) <> "</td></tr>"
    , "<tr><td>fecho de (σ1σ2⁻¹)²</td><td>figura-oito, Δ(t) = "
        <> showPoly (fromMaybe polyZero (alexander 3 [ 1, -2, 1, -2 ]))
        <> "</td></tr>"
    , "<tr><td>fecho de (σ1σ2)⁵</td><td>nó tórico T(3,5), Δ(t) = "
        <> showPoly (fromMaybe polyZero (alexander 3 (powerWord [ 1, 2 ] 5)))
        <> "</td></tr>"
    , "<tr><td>A13 = σ2σ1²σ2⁻¹</td><td>trança pura, lk(1,3) = 1</td></tr>"
    , "</table>"
    , "<h2>API (JSON)</h2>"
    , "<p><a href=\"/api/resumo\">/api/resumo</a> · "
        <> "<a href=\"/api/relacoes\">/api/relacoes</a> · "
        <> "<a href=\"/api/normal?n=3&amp;palavra=1,2,1\">/api/normal?n=3&amp;palavra=1,2,1</a> · "
        <> "<a href=\"/api/burau?n=3&amp;palavra=1,2\">/api/burau</a> · "
        <> "<a href=\"/api/fecho?n=2&amp;palavra=1,1,1\">/api/fecho</a> · "
        <> "<a href=\"/api/enlace?n=3&amp;palavra=2,1,1,-2\">/api/enlace</a></p>"
    , "<p>Palavra: inteiros separados por vírgula, k = σ<sub>k</sub>, "
        <> "−k = σ<sub>k</sub><sup>−1</sup>. Servidor só em 127.0.0.1:3860.</p>"
    , "<span class=\"etiqueta\">σ1 por cima, σ2 por baixo — confira o diagrama</span>"
    , "</div><div class=\"tabua\"></div></div></body></html>"
    ]
    <> "\n"

-- API JSON ------------------------------------------------------------------

jsonStr :: String -> String
jsonStr s =
  "\""
    <> strReplaceAll (strReplaceAll s "\\" "\\\\") "\"" "\\\""
    <> "\""

jsonBool :: Boolean -> String
jsonBool true = "true"
jsonBool false = "false"

jsonIntArr :: Array Int -> String
jsonIntArr xs = "[" <> joinWith "," (mapArr showInt xs) <> "]"

jsonHalfMatrix :: Array (Array Int) -> String
jsonHalfMatrix m =
  "["
    <> joinWith ","
        (mapArr (\row -> "[" <> joinWith "," (mapArr showHalf row) <> "]") m)
    <> "]"

apiJson :: String -> Int -> Word -> String
apiJson rota n w =
  if rota == "resumo" then
    "{\"projeto\":\"ARA 386\",\"tema\":\"teoria das tranças\","
      <> "\"linguagem\":\"PureScript\",\"porta\":3860,"
      <> "\"slogan\":" <> jsonStr slogan <> "}"
  else if rota == "relacoes" then
    "{\"relacao_de_artin\":"
      <> jsonBool (braidsEqual 3 [ 1, 2, 1 ] [ 2, 1, 2 ])
      <> ",\"forma_normal\":" <> jsonStr (showNormal (normalForm 3 [ 1, 2, 1 ]))
      <> ",\"comutacao_distante\":"
      <> jsonBool (braidsEqual 4 [ 1, 3 ] [ 3, 1 ])
      <> ",\"volta_inteira_central\":"
      <> jsonBool
          (braidsEqual 3 ([ 1, 2, 1, 2, 1, 2 ] <> [ 1 ]) ([ 1 ] <> [ 1, 2, 1, 2, 1, 2 ]))
      <> "}"
  else if rota == "normal" then
    let
      nf = normalForm n w
    in
      "{\"n\":" <> showInt n
        <> ",\"palavra\":" <> jsonIntArr w
        <> ",\"forma_normal\":" <> jsonStr (showNormal nf)
        <> ",\"infimo\":" <> showInt nf.inf
        <> ",\"comprimento_canonico\":" <> showInt (canonicalLength nf)
        <> ",\"permutacao\":"
        <> jsonIntArr (mapArr (\x -> x + 1) (permOfWord n w))
        <> ",\"expoente\":" <> showInt (exponentSum w)
        <> ",\"pura\":" <> jsonBool (isPure n w)
        <> "}"
  else if rota == "burau" then
    "{\"n\":" <> showInt n
      <> ",\"palavra\":" <> jsonIntArr w
      <> ",\"burau_reduzida\":["
      <> joinWith ","
          ( mapArr
              ( \row ->
                  "[" <> joinWith "," (mapArr (jsonStr <<< showPoly) row) <> "]"
              )
              (burau n w)
          )
      <> "],\"determinante\":" <> jsonStr (showPoly (detPoly (burau n w)))
      <> "}"
  else if rota == "fecho" then
    let
      alex = alexander n w
      alexJson = case alex of
        Nothing -> "null"
        Just p -> jsonStr (showPoly p)
      detJson = case knotDeterminant n w of
        Nothing -> "null"
        Just d -> showInt d
      genusJson =
        if isPositive w then showInt (seifertGenusPositive n w) else "null"
    in
      "{\"n\":" <> showInt n
        <> ",\"palavra\":" <> jsonIntArr w
        <> ",\"componentes\":" <> showInt (closureComponents n w)
        <> ",\"expoente\":" <> showInt (exponentSum w)
        <> ",\"alexander\":" <> alexJson
        <> ",\"determinante_do_no\":" <> detJson
        <> ",\"genero_de_seifert\":" <> genusJson
        <> "}"
  else if rota == "enlace" then
    "{\"n\":" <> showInt n
      <> ",\"palavra\":" <> jsonIntArr w
      <> ",\"pura\":" <> jsonBool (isPure n w)
      <> ",\"componentes\":" <> showInt (closureComponents n w)
      <> ",\"matriz_de_enlace\":" <> jsonHalfMatrix (doubledLinking n w)
      <> ",\"enlace_entre_componentes\":"
      <> jsonHalfMatrix (doubledComponentLinking n w)
      <> "}"
  else
    "{\"erro\":\"rota desconhecida\"}"

-- Testes internos -----------------------------------------------------------

type Check = { nome :: String, ok :: Boolean }

check :: String -> Boolean -> Check
check nome ok = { nome: nome, ok: ok }

normalExponent :: Int -> NormalForm -> Int
normalExponent n nf =
  nf.inf * (n * (n - 1) / 2)
    + sumInt (mapArr permLength nf.factors)

normalPerm :: Int -> NormalForm -> Perm
normalPerm n nf =
  let
    deltaPart =
      if absInt nf.inf `mod` 2 == 1 then deltaPerm n else identityPerm n
  in
    foldl composePerm deltaPart nf.factors

leftWeighted :: Int -> NormalForm -> Boolean
leftWeighted n nf =
  allArr
    ( \j ->
        eqArrInt
          (meetPerm (complementPerm (at nf.factors j)) (at nf.factors (j + 1)))
          (identityPerm n)
    )
    (range 0 (length nf.factors - 2))

alexStr :: Int -> Word -> String
alexStr n w = case alexander n w of
  Nothing -> "null"
  Just p -> showPoly p

checks :: Unit -> Array Check
checks _ =
  [ check "relação de Artin em B3" (braidsEqual 3 [ 1, 2, 1 ] [ 2, 1, 2 ])
  , check "relação de Artin em B4 (σ2σ3σ2)" (braidsEqual 4 [ 2, 3, 2 ] [ 3, 2, 3 ])
  , check "relação de Artin com inversos" (braidsEqual 3 [ -1, -2, -1 ] [ -2, -1, -2 ])
  , check "comutação distante σ1σ3" (braidsEqual 4 [ 1, 3 ] [ 3, 1 ])
  , check "comutação distante σ1σ4 em B5" (braidsEqual 5 [ 1, 4 ] [ 4, 1 ])
  , check "σ1σ2 ≠ σ2σ1" (not (braidsEqual 3 [ 1, 2 ] [ 2, 1 ]))
  , check "σ1σ1^-1 = e" (braidsEqual 3 [ 1, -1 ] [])
  , check "inversa da palavra" (braidsEqual 4 ([ 1, -2, 3 ] <> inverseWord [ 1, -2, 3 ]) [])
  , check "Δ em B3 é σ1σ2σ1" (showNormal (normalForm 3 [ 1, 2, 1 ]) == "Δ")
  , check "Δ^2 = (σ1σ2)^3" (showNormal (normalForm 3 [ 1, 2, 1, 2, 1, 2 ]) == "Δ^2")
  , check "Δ^2 central em B3"
      (braidsEqual 3 ([ 1, 2, 1, 2, 1, 2 ] <> [ 2 ]) ([ 2 ] <> [ 1, 2, 1, 2, 1, 2 ]))
  , check "Δ^2 em B4 é (σ1σ2σ3)^4"
      (showNormal (normalForm 4 (powerWord [ 1, 2, 3 ] 4)) == "Δ^2")
  , check "forma normal de σ1^-1"
      (showNormal (normalForm 3 [ -1 ]) == "Δ^-1 · [σ1σ2]")
  , check "forma normal do figura-oito"
      ( showNormal (normalForm 3 [ 1, -2, 1, -2 ])
          == "Δ^-2 · [σ1] · [σ1σ2] · [σ2] · [σ2σ1]"
      )
  , check "forma normal de A13"
      ( showNormal (normalForm 3 [ 2, 1, 1, -2 ])
          == "Δ^-1 · [σ1σ2] · [σ2] · [σ2σ1]"
      )
  , check "forma normal da palavra vazia" (showNormal (normalForm 4 []) == "e")
  , check "forma normal de σ1^2 em B3"
      (showNormal (normalForm 3 [ 1, 1 ]) == "[σ1] · [σ1]")
  , check "expoente confere com a forma normal (B4)"
      ( normalExponent 4 (normalForm 4 [ 1, -2, 3, 2, -1, 3 ])
          == exponentSum [ 1, -2, 3, 2, -1, 3 ]
      )
  , check "permutação confere com a forma normal (B4)"
      ( eqArrInt
          (normalPerm 4 (normalForm 4 [ 1, -2, 3, 2, -1, 3 ]))
          (permOfWord 4 [ 1, -2, 3, 2, -1, 3 ])
      )
  , check "fatoração left-weighted (B5)"
      (leftWeighted 5 (normalForm 5 [ 1, 2, -3, 4, -2, 1, 3, -4, 2 ]))
  , check "palavras equivalentes, mesma forma normal"
      ( eqNormal
          (normalForm 4 [ 1, 3, 2, 1, 2 ])
          (normalForm 4 [ 3, 1, 2, 1, 2 ])
      )
  , check "permutação de σ1σ2 em B3"
      (eqArrInt (permOfWord 3 [ 1, 2 ]) [ 1, 2, 0 ])
  , check "σ1^2 é pura em B3" (isPure 3 [ 1, 1 ])
  , check "σ1 não é pura" (not (isPure 3 [ 1 ]))
  , check "volta inteira é pura" (isPure 3 [ 1, 2, 1, 2, 1, 2 ])
  , check "fecho do trevo tem 1 componente" (closureComponents 2 [ 1, 1, 1 ] == 1)
  , check "fecho de Hopf tem 2 componentes" (closureComponents 2 [ 1, 1 ] == 2)
  , check "fecho da volta inteira tem 3 componentes"
      (closureComponents 3 [ 1, 2, 1, 2, 1, 2 ] == 3)
  , check "fecho da identidade em B4 tem 4 componentes"
      (closureComponents 4 [] == 4)
  , check "fecho de T(3,5) tem 1 componente"
      (closureComponents 3 (powerWord [ 1, 2 ] 5) == 1)
  , check "soma de expoentes do figura-oito" (exponentSum [ 1, -2, 1, -2 ] == 0)
  , check "enlace de Hopf lk = 1"
      (eqArrArrInt (doubledLinking 2 [ 1, 1 ]) [ [ 0, 2 ], [ 2, 0 ] ])
  , check "enlace entre componentes de Hopf"
      (eqArrArrInt (doubledComponentLinking 2 [ 1, 1 ]) [ [ 0, 2 ], [ 2, 0 ] ])
  , check "A12 tem lk(1,2) = 1"
      (eqArrArrInt (doubledLinking 3 [ 1, 1 ]) [ [ 0, 2, 0 ], [ 2, 0, 0 ], [ 0, 0, 0 ] ])
  , check "A13 tem lk(1,3) = 1"
      ( eqArrArrInt (doubledLinking 3 [ 2, 1, 1, -2 ])
          [ [ 0, 0, 2 ], [ 0, 0, 0 ], [ 2, 0, 0 ] ]
      )
  , check "volta inteira enlaça cada par uma vez"
      ( eqArrArrInt (doubledLinking 3 [ 1, 2, 1, 2, 1, 2 ])
          [ [ 0, 2, 2 ], [ 2, 0, 2 ], [ 2, 2, 0 ] ]
      )
  , check "Burau de σ1 em B3"
      ( showMatrix (burau 3 [ 1 ]) == "  [ -t , 1 ]\n  [ 0 , 1 ]" )
  , check "Burau de σ2 em B3"
      ( showMatrix (burau 3 [ 2 ]) == "  [ 1 , 0 ]\n  [ t , -t ]" )
  , check "Burau de σ1σ2 em B3"
      ( showMatrix (burau 3 [ 1, 2 ]) == "  [ 0 , -t ]\n  [ t , -t ]" )
  , check "Burau respeita a relação de Artin"
      (eqMatrix (burau 3 [ 1, 2, 1 ]) (burau 3 [ 2, 1, 2 ]))
  , check "Burau respeita comutação distante em B5"
      (eqMatrix (burau 5 [ 1, 4 ]) (burau 5 [ 4, 1 ]))
  , check "Burau de σ2σ2^-1 em B4 é a identidade"
      (eqMatrix (burau 4 [ 2, -2 ]) (identityMatrix 3))
  , check "Burau de σ1^-1σ1 em B4 é a identidade"
      (eqMatrix (burau 4 [ -1, 1 ]) (identityMatrix 3))
  , check "Burau da volta inteira é t^3 I"
      ( eqMatrix (burau 3 [ 1, 2, 1, 2, 1, 2 ])
          [ [ polyT 3, polyZero ], [ polyZero, polyT 3 ] ]
      )
  , check "det Burau(σ1σ2) = t^2"
      (eqPoly (detPoly (burau 3 [ 1, 2 ])) (polyT 2))
  , check "det Burau(figura-oito) = 1"
      (eqPoly (detPoly (burau 3 [ 1, -2, 1, -2 ])) polyOne)
  , check "Alexander do trevo (σ1^3)"
      (alexStr 2 [ 1, 1, 1 ] == "t - 1 + t^-1")
  , check "Alexander do trevo ((σ1σ2)^2)"
      (alexStr 3 [ 1, 2, 1, 2 ] == "t - 1 + t^-1")
  , check "Alexander do figura-oito"
      (alexStr 3 [ 1, -2, 1, -2 ] == "-t + 3 - t^-1")
  , check "Alexander do nó trivial" (alexStr 3 [ 1, -2 ] == "1")
  , check "Alexander de T(3,5)"
      ( alexStr 3 (powerWord [ 1, 2 ] 5)
          == "t^4 - t^3 + t - 1 + t^-1 - t^-3 + t^-4"
      )
  , check "Alexander de T(4,3)"
      ( alexStr 4 (powerWord [ 1, 2, 3 ] 3)
          == "t^3 - t^2 + 1 - t^-2 + t^-3"
      )
  , check "Alexander de Hopf é null (enlace)" (alexStr 2 [ 1, 1 ] == "null")
  , check "determinante do trevo é 3" (knotDeterminant 2 [ 1, 1, 1 ] == Just 3)
  , check "determinante do figura-oito é 5"
      (knotDeterminant 3 [ 1, -2, 1, -2 ] == Just 5)
  , check "determinante do nó trivial é 1" (knotDeterminant 3 [ 1, -2 ] == Just 1)
  , check "estabilização preserva o trevo"
      (alexStr 3 [ 1, 1, 1, 2 ] == "t - 1 + t^-1")
  , check "conjugação preserva Alexander"
      ( alexStr 3 ([ 2 ] <> [ 1, -2, 1, -2 ] <> [ -2 ])
          == "-t + 3 - t^-1"
      )
  , check "gênero de Seifert do trevo é 1" (seifertGenusPositive 2 [ 1, 1, 1 ] == 1)
  , check "gênero de Seifert de T(3,5) é 4"
      (seifertGenusPositive 3 (powerWord [ 1, 2 ] 5) == 4)
  , check "gênero de Seifert de Hopf é 0" (seifertGenusPositive 2 [ 1, 1 ] == 0)
  , check "Artin: σ1 manda x1 em x1 x2 x1^-1"
      (eqArrInt (artinApply [ 1 ] [ 1 ]) [ 1, 2, -1 ])
  , check "Artin: σ1 manda x2 em x1" (eqArrInt (artinApply [ 1 ] [ 2 ]) [ 1 ])
  , check "Artin: σ1 fixa x3" (eqArrInt (artinApply [ 1 ] [ 3 ]) [ 3 ])
  , check "Artin: σ1^-1 manda x1 em x2" (eqArrInt (artinApply [ -1 ] [ 1 ]) [ 2 ])
  , check "Artin: σ1^-1 manda x2 em x2^-1 x1 x2"
      (eqArrInt (artinApply [ -1 ] [ 2 ]) [ -2, 1, 2 ])
  , check "Artin respeita a relação de trança"
      ( eqArrInt (artinApply [ 1, 2, 1 ] [ 2 ]) (artinApply [ 2, 1, 2 ] [ 2 ]) )
  , check "Artin preserva x1x2x3"
      (eqArrInt (artinApply [ 1, -2, 1, 2 ] [ 1, 2, 3 ]) [ 1, 2, 3 ])
  , check "parse de palavra" (parseWord "1 2 -1" == Just [ 1, 2, -1 ])
  , check "parse com vírgulas e s" (parseWord "s1,s2^-1" == Just [ 1, -2 ])
  , check "parse inválido" (parseWord "1 x 2" == Nothing)
  , check "showWord" (showWord [ 1, -2 ] == "σ1 σ2^-1")
  , check "grafico contém os dois diagramas"
      (strIndexOf (graficoSvg unit) "σ1 σ2 σ1" >= 0 && strIndexOf (graficoSvg unit) "σ2 σ1 σ2" >= 0)
  , check "pagina contém o título"
      (strIndexOf (paginaHtml unit) "Teoria das tranças" >= 0)
  , check "api resumo" (strIndexOf (apiJson "resumo" 3 [ 1 ]) "PureScript" >= 0)
  , check "api fecho do trevo"
      (strIndexOf (apiJson "fecho" 2 [ 1, 1, 1 ]) "\"determinante_do_no\":3" >= 0)
  , check "demo contém o trevo" (strIndexOf (demoText unit) "trevo" >= 0)
  ]

-- Igualdade para Maybe Int / Maybe Word nos testes.
instance eqMaybeInt :: Eq (Maybe Int) where
  eq Nothing Nothing = true
  eq (Just a) (Just b) = a == b
  eq _ _ = false

instance eqMaybeWord :: Eq (Maybe Word) where
  eq Nothing Nothing = true
  eq (Just a) (Just b) = eqArrInt a b
  eq _ _ = false

testesText :: Unit -> String
testesText _ =
  let
    cs = checks unit
    falhas = filterArr (\c -> not c.ok) cs
    linhasFalha = mapArr (\c -> "FALHOU: " <> c.nome) falhas
  in
    joinWith "\n"
      ( linhasFalha
          <> [ "Testes PureScript: "
                <> showInt (length cs - length falhas)
                <> "/"
                <> showInt (length cs)
                <> " passaram"
            ]
      )

-- CLI -----------------------------------------------------------------------

printLine :: String -> IO Unit
printLine s = printStr (s <> "\n")

erroUso :: String -> IO Unit
erroUso msg = do
  printLine ("Erro: " <> msg)
  printLine "Veja ./bin/ara386 ajuda"
  setExitCode 2

-- Argumentos depois do comando: [n] [palavra...]
parseNWord :: Int -> Word -> Array String -> Maybe { n :: Int, word :: Word }
parseNWord defaultN defaultWord args =
  if null args then Just { n: defaultN, word: defaultWord }
  else
    let
      n = parseIntOr (at args 0) 999999
      wordArgs = tail args
    in
      if n == 999999 then Nothing
      else if null wordArgs then
        if validWord n defaultWord then Just { n: n, word: defaultWord }
        else Nothing
      else case parseWord (joinWith " " wordArgs) of
        Nothing -> Nothing
        Just w ->
          if validWord n w then Just { n: n, word: w } else Nothing

comPalavra :: Int -> Word -> Array String -> (Int -> Word -> String) -> IO Unit
comPalavra defaultN defaultWord args f = case parseNWord defaultN defaultWord args of
  Nothing ->
    erroUso "esperado [n] [palavra] com 2 <= n <= 8 e geradores entre -(n-1) e (n-1), sem zero"
  Just nw -> printLine (f nw.n nw.word)

dispatch :: Array String -> IO Unit
dispatch args =
  let
    cmd = headOr "ajuda" args
    rest = tail args
  in
    if cmd == "--version" || cmd == "-v" || cmd == "version" then
      printLine "ARA 386 1.0.0"
    else if cmd == "demo" then printLine (demoText unit)
    else if cmd == "relacoes" then printLine (relacoesText unit)
    else if cmd == "normal" then
      comPalavra 3 [ 1, -2, 1, -2 ] rest normalText
    else if cmd == "burau" then comPalavra 3 [ 1, 2 ] rest burauText
    else if cmd == "fecho" then comPalavra 2 [ 1, 1, 1 ] rest fechoText
    else if cmd == "enlace" then
      comPalavra 3 [ 2, 1, 1, -2 ] rest enlaceText
    else if cmd == "artin" then comPalavra 3 [ 1 ] rest artinText
    else if cmd == "grafico" then printStr (graficoSvg unit)
    else if cmd == "pagina" then printStr (paginaHtml unit)
    else if cmd == "api" then
      let
        rota = headOr "" rest
        rotas = [ "resumo", "relacoes", "normal", "burau", "fecho", "enlace" ]
      in
        if not (anyArr (\r -> r == rota) rotas) then
          erroUso "rota de api desconhecida (resumo, relacoes, normal, burau, fecho, enlace)"
        else
          comPalavra 3 [ 1, 2, 1 ] (tail rest) (\n w -> apiJson rota n w)
    else if cmd == "testes" then do
      printLine (testesText unit)
      when (anyArr (\c -> not c.ok) (checks unit)) (setExitCode 1)
    else if cmd == "ajuda" || cmd == "--help" || cmd == "-h" || cmd == "help" then
      printLine (ajudaText unit)
    else erroUso ("comando desconhecido: " <> cmd)

main :: IO Unit
main = do
  args <- argv
  dispatch args
