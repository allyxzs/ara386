-- Prelude mínimo escrito para o ARA 386.
--
-- O compilador PureScript (purs) não embute biblioteca alguma: o
-- Prelude oficial é um pacote externo. Para o projeto não depender
-- de nenhum pacote, este módulo vendoriza apenas o mínimo de que o
-- núcleo precisa: classes de operadores (+, -, *, /, ==, <, <>),
-- Unit, Ordering, Show e as classes de mônada para a notação `do`.
-- As primitivas vêm por FFI de Prelude.js (aritmética do JavaScript).
module Prelude where

import Prim

-- Unidade -------------------------------------------------------------------

foreign import data Unit :: Type

foreign import unit :: Unit

-- Ordenação -----------------------------------------------------------------

data Ordering = LT | EQ | GT

-- Semigrupo e monoide -------------------------------------------------------

class Semigroup a where
  append :: a -> a -> a

infixr 5 append as <>

class Semigroup a <= Monoid a where
  mempty :: a

foreign import primStringAppend :: String -> String -> String

instance semigroupString :: Semigroup String where
  append = primStringAppend

instance monoidString :: Monoid String where
  mempty = ""

foreign import primArrayAppend :: forall a. Array a -> Array a -> Array a

instance semigroupArray :: Semigroup (Array a) where
  append = primArrayAppend

instance monoidArray :: Monoid (Array a) where
  mempty = []

-- Aritmética ----------------------------------------------------------------

class Semiring a where
  zero :: a
  one :: a
  add :: a -> a -> a
  mul :: a -> a -> a

infixl 6 add as +

infixl 7 mul as *

class Semiring a <= Ring a where
  sub :: a -> a -> a

infixl 6 sub as -

negate :: forall a. Ring a => a -> a
negate x = zero - x

class Ring a <= CommutativeRing a

class CommutativeRing a <= EuclideanRing a where
  degree :: a -> Int
  div :: a -> a -> a
  mod :: a -> a -> a

infixl 7 div as /

foreign import primIntAdd :: Int -> Int -> Int
foreign import primIntMul :: Int -> Int -> Int
foreign import primIntSub :: Int -> Int -> Int
foreign import primIntDiv :: Int -> Int -> Int
foreign import primIntMod :: Int -> Int -> Int
foreign import primIntDegree :: Int -> Int

instance semiringInt :: Semiring Int where
  zero = 0
  one = 1
  add = primIntAdd
  mul = primIntMul

instance ringInt :: Ring Int where
  sub = primIntSub

instance commutativeRingInt :: CommutativeRing Int

instance euclideanRingInt :: EuclideanRing Int where
  degree = primIntDegree
  div = primIntDiv
  mod = primIntMod

foreign import primNumberAdd :: Number -> Number -> Number
foreign import primNumberMul :: Number -> Number -> Number
foreign import primNumberSub :: Number -> Number -> Number
foreign import primNumberDiv :: Number -> Number -> Number

instance semiringNumber :: Semiring Number where
  zero = 0.0
  one = 1.0
  add = primNumberAdd
  mul = primNumberMul

instance ringNumber :: Ring Number where
  sub = primNumberSub

instance commutativeRingNumber :: CommutativeRing Number

instance euclideanRingNumber :: EuclideanRing Number where
  degree _ = 1
  div = primNumberDiv
  mod x y = x - primNumberMul (primNumberDiv x y) y

-- Igualdade e ordem ---------------------------------------------------------

class Eq a where
  eq :: a -> a -> Boolean

infix 4 eq as ==

notEq :: forall a. Eq a => a -> a -> Boolean
notEq a b = not (eq a b)

infix 4 notEq as /=

foreign import primIntEq :: Int -> Int -> Boolean
foreign import primNumberEq :: Number -> Number -> Boolean
foreign import primStringEq :: String -> String -> Boolean
foreign import primBooleanEq :: Boolean -> Boolean -> Boolean
foreign import primCharEq :: Char -> Char -> Boolean

instance eqInt :: Eq Int where
  eq = primIntEq

instance eqNumber :: Eq Number where
  eq = primNumberEq

instance eqString :: Eq String where
  eq = primStringEq

instance eqBoolean :: Eq Boolean where
  eq = primBooleanEq

instance eqChar :: Eq Char where
  eq = primCharEq

class Eq a <= Ord a where
  compare :: a -> a -> Ordering

foreign import primIntLt :: Int -> Int -> Boolean
foreign import primNumberLt :: Number -> Number -> Boolean
foreign import primStringLt :: String -> String -> Boolean

instance ordInt :: Ord Int where
  compare a b =
    if primIntEq a b then EQ
    else if primIntLt a b then LT
    else GT

instance ordNumber :: Ord Number where
  compare a b =
    if primNumberEq a b then EQ
    else if primNumberLt a b then LT
    else GT

instance ordString :: Ord String where
  compare a b =
    if primStringEq a b then EQ
    else if primStringLt a b then LT
    else GT

lt :: forall a. Ord a => a -> a -> Boolean
lt a b = case compare a b of
  LT -> true
  _ -> false

infix 4 lt as <

lte :: forall a. Ord a => a -> a -> Boolean
lte a b = case compare a b of
  GT -> false
  _ -> true

infix 4 lte as <=

gt :: forall a. Ord a => a -> a -> Boolean
gt a b = case compare a b of
  GT -> true
  _ -> false

infix 4 gt as >

gte :: forall a. Ord a => a -> a -> Boolean
gte a b = case compare a b of
  LT -> false
  _ -> true

infix 4 gte as >=

min :: forall a. Ord a => a -> a -> a
min a b = if a <= b then a else b

max :: forall a. Ord a => a -> a -> a
max a b = if a >= b then a else b

clamp :: forall a. Ord a => a -> a -> a -> a
clamp lo hi x = min hi (max lo x)

-- Booleanos -----------------------------------------------------------------
-- Atenção: conj/disj são funções comuns, logo && e || avaliam os dois
-- lados (sem curto-circuito). Guardas que protegem acessos devem usar
-- if/then/else, como faz o núcleo em eqArrInt e na forma normal.

not :: Boolean -> Boolean
not true = false
not false = true

conj :: Boolean -> Boolean -> Boolean
conj true true = true
conj _ _ = false

infixr 3 conj as &&

disj :: Boolean -> Boolean -> Boolean
disj false false = false
disj _ _ = true

infixr 2 disj as ||

otherwise :: Boolean
otherwise = true

-- Show ----------------------------------------------------------------------

class Show a where
  show :: a -> String

foreign import primShowInt :: Int -> String
foreign import primShowNumber :: Number -> String
foreign import primShowString :: String -> String
foreign import primShowBoolean :: Boolean -> String

instance showInt :: Show Int where
  show = primShowInt

instance showNumber :: Show Number where
  show = primShowNumber

instance showString :: Show String where
  show = primShowString

instance showBoolean :: Show Boolean where
  show = primShowBoolean

instance showUnit :: Show Unit where
  show _ = "unit"

-- Funções -------------------------------------------------------------------

id :: forall a. a -> a
id x = x

const :: forall a b. a -> b -> a
const x _ = x

flip :: forall a b c. (a -> b -> c) -> b -> a -> c
flip f b a = f a b

compose :: forall a b c. (b -> c) -> (a -> b) -> a -> c
compose f g x = f (g x)

infixr 9 compose as <<<

composeFlipped :: forall a b c. (a -> b) -> (b -> c) -> a -> c
composeFlipped f g x = g (f x)

infixr 9 composeFlipped as >>>

applyFn :: forall a b. (a -> b) -> a -> b
applyFn f x = f x

infixr 0 applyFn as $

-- Mônadas (para a notação do) ----------------------------------------------

class Functor f where
  map :: forall a b. (a -> b) -> f a -> f b

infixl 4 map as <$>

class Functor f <= Apply f where
  apply :: forall a b. f (a -> b) -> f a -> f b

infixl 4 apply as <*>

class Apply f <= Applicative f where
  pure :: forall a. a -> f a

class Apply m <= Bind m where
  bind :: forall a b. m a -> (a -> m b) -> m b

infixl 1 bind as >>=

class (Applicative m, Bind m) <= Monad m

class Discard a where
  discard :: forall f b. Bind f => f a -> (Unit -> f b) -> f b

instance discardUnit :: Discard Unit where
  discard fa f = bind fa (\_ -> f unit)

when :: forall m. Applicative m => Boolean -> m Unit -> m Unit
when true action = action
when false _ = pure unit

unless :: forall m. Applicative m => Boolean -> m Unit -> m Unit
unless b action = when (not b) action

void :: forall f a. Functor f => f a -> f Unit
void fa = map (\_ -> unit) fa
