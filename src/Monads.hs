-- author: JT

-- See - https://stackoverflow.com/a/8877609
{-# LANGUAGE DerivingVia, DeriveFunctor, StandaloneDeriving #-}

module Monads (
  Monads.Maybe
  , Cubed
  , Maybe3
) where
import Prelude hiding (Nothing, Just)
import Control.Monad (ap)

type Cubed f a = f ( f (f a) )

class Functor m => Monad m where
  -- laws:
  -- - μ natural on T2 -> T
  --   - GIVEN: f :: a -> b
  --   - μ<b> ∘ T2(f) = T(f) ∘ μ<a> => `mu<::m2 b -> m b> . ((fmap . fmap) f) = (fmap f) . mu<::m2 a -> m a>`
  -- - η natural on ID -> T
  --   - GIVEN: f :: a -> b
  --   - T(f) ∘ η<a> = η<b> ∘ f => `(fmap f) . pure<::a -> m a> = pure<::b -> m b> . f`
  -- - μ ∘ Tμ = μ ∘ μT       => `mu<::m2 a -> m a> . (fmap mu<::m2 a -> m a>) = mu<::m2 a -> m a> . mu<::m3 a -> m2 a>`
  -- - μ ∘ Tη = μ ∘ ηT = id  => `mu<::m2 a -> m a> . (fmap pure<::a -> m a>) = mu<::m2 a -> m a> . pure<::m a -> m2 a> = id<::m a -> m a>`
  mu :: m (m a) -> m a -- μ
  pure :: a -> m a     -- η

bind :: (Monads.Monad m) => m a -> (a -> m b) -> m b
bind v f = mu $ fmap f v

-- `mu = \v -> bind v id<::m b -> m b>`
-- where `a = m b` in the type signature of `bind`
--
--
--

newtype ViaMonad m a = ViaMonad (m a)
  deriving (Prelude.Functor)

instance Monads.Monad m => Prelude.Applicative (ViaMonad m) where
  pure = ViaMonad . Monads.pure
  (<*>) = ap

instance Monads.Monad m => Prelude.Monad (ViaMonad m) where
  ViaMonad mx >>= f = ViaMonad $ bind mx f'
    where f' x = let ViaMonad mb = f x in mb -- apply and unwrap

-- Monads.Monad => Prelude.Monad where (>>=) = bind; return = pure;

--   laws:
--   
--   - `return x >>= h ≡ h x`
--     - `return v >>= h ]--> bind (return x) h ]--> bind (pure x) h`
--     `]--> mu $ fmap h (pure x) = mu . (fmap h) . pure $ x`
--     - GOAL: `mu::<m2 b -> m b> . (fmap h) . pure<::a -> m a> ≡ h`
--     - `mu . (fmap h) . pure::<a -> m a> ]--> `mu . pure<::m b -> m2 b> . h` -- naturality square of `pure`
--     `]--> id<::mb -> mb> . h` -- unitor diagram on monad m
--     `]--> h` ∎
--   
--   - `v >>= return ≡ v`
--     - `v >>= return  ]--> bind v return ]--> bind v pure`
--     `]--> mu $ fmap pure v = mu . (fmap pure) $ v`
--     - GOAL: `mu::<m2 a -> m a> . (fmap pure::<a -> m a>) ≡ id`
--     - `mu::<m2 a -> m a> . (fmap pure::<a -> m a>) ]--> id::<m a -> m a>` ∎
--   
--   - `(v >>= g) >>= h ≡ v >>= (\x -> (g x >>= h))`
--     - `(v >>= g) >>= h ]--> bind (bind v f) h ]--> mu $ fmap h (mu $ fmap g v)`
--     `]--> mu<::m2 c -> m c> . (fmap h) . mu<::m2 b -> m b> . (fmap g) $ v<::b>`
--     `]--> mu<::m2 c -> m c> . mu<::m3 c -> m2 c> . ((fmap . fmap) h) . (fmap g) $ v` -- naturality square of `mu`
--     `]--> mu<::m2 c -> m c> . (fmap mu<::m2 c -> m c>) . ((fmap . fmap) h) . (fmap g) $ v` -- associativity diagram on monad m
--     `]--> mu<::m2 c -> m c> . (fmap (mu . (fmap h) . g)) $ v` -- functor composition law
--     `]--> mu<::m2 c -> m c> . (fmap ((\u -> (bind u h)) . g )) $ v`
--     `]--> mu<::m2 c -> m c> . (fmap (\u -> (bind (g u) h))) $ v`
--     `]--> bind v (\u -> (bind (g u) h))`
--     `]--> v >>= (\u -> (g u >>= h))` ∎

--- Maybe Monad ---
data Maybe a = Just a | Nothing
  deriving (Show)

type Maybe3 a = Cubed Monads.Maybe a

instance Functor Monads.Maybe where
  fmap f (Monads.Just x) = Monads.Just $ f x
  fmap _f Monads.Nothing = Monads.Nothing

instance Monads.Monad Monads.Maybe where
  mu Monads.Nothing = Monads.Nothing
  mu (Monads.Just Monads.Nothing) = Monads.Nothing
  mu (Monads.Just x ) = x

  pure = Monads.Just

deriving via (ViaMonad Monads.Maybe) instance Prelude.Applicative Monads.Maybe
deriving via (ViaMonad Monads.Maybe) instance Prelude.Monad Monads.Maybe

-- TODO: can this be generic over type constructor `f` (or `m` restrict to Monads.Monad)
-- in place of `Monads.Maybe`?
weNeedToGoDeeper :: [a] -> [Monads.Maybe a]

weNeedToGoDeeper l = Monads.Nothing : map Monads.Just l

pow3 :: [a] -> [ Maybe3 a ]
pow3 initLs =
  let
    pow1 = weNeedToGoDeeper initLs
    pow2 = weNeedToGoDeeper pow1
  in weNeedToGoDeeper pow2

bottomAndTop :: (Monads.Monad m) => [Cubed m a] -> ([m a], [m a])

bottomAndTop top_left =
  let
    topRight = map (fmap mu) top_left
    bottomLeft = map mu top_left
    bottomRes = map mu bottomLeft
    topRes = map mu topRight
  in (topRes, bottomRes)

testBind :: [a] -> (a -> Monads.Maybe b) -> [Monads.Maybe b]
-- ignoring the fact that monad laws say that the mapper func must
-- be just f because we want to test that we have obeyed monad laws
testBind initLs f = (Nothing >>= f) : map ((>>= f) . Monads.pure) initLs

maybeTestMain :: IO()
maybeTestMain =
  do
    let init = [()]
    let results = bottomAndTop $ pow3 init
    print results
    let initBind = [True, False]
    let bindRes = testBind initBind f
    print bindRes
  where
    f True = Just ()
    f False = Nothing

--- End Maybe Monad ---

--- List Monad ---
data List a = Empty | Cons a (List a)
  deriving (Show, Eq)

instance Functor Monads.List where
  fmap _f Empty = Empty
  fmap f (Cons x xs) = Cons (f x) (fmap f xs)

instance Monads.Monad Monads.List where
  mu Empty = Empty
  mu (Cons inner rest) = case inner of 
    Cons x inRest -> Cons x ( mu (Cons inRest rest) )
    Empty -> mu rest
  pure x = Cons x Empty

deriving via (ViaMonad Monads.List) instance Prelude.Applicative Monads.List
deriving via (ViaMonad Monads.List) instance Prelude.Monad Monads.List
