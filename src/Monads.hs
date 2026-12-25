module Monad (
  Monad.Maybe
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

bind :: (Monad.Monad m) => m a -> (a -> m b) -> m b
bind v f = mu $ fmap f v

-- `mu = \v -> bind v id<::m b -> m b>`
-- where `a = m b` in the type signature of `bind`

-- Monad.Monad => Prelude.Monad where (>>=) = bind; return = pure;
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

type Maybe3 a = Cubed Monad.Maybe a

instance Functor Monad.Maybe where
  fmap f (Monad.Just x) = Monad.Just $ f x
  fmap _f Monad.Nothing = Monad.Nothing

instance Monad.Monad Monad.Maybe where
  mu Monad.Nothing = Monad.Nothing
  mu (Monad.Just Monad.Nothing) = Monad.Nothing
  mu (Monad.Just x ) = x

  pure = Monad.Just

instance Prelude.Monad Monad.Maybe where
  (>>=) = bind

instance Prelude.Applicative Monad.Maybe where
  pure = Monad.pure
  (<*>) = ap

-- TODO: can this be generic over type constructor `f` (or `m` restrict to Monad.Monad)
-- in place of `Monad.Maybe`?
weNeedToGoDeeper :: [a] -> [Monad.Maybe a]

weNeedToGoDeeper l = Monad.Nothing : map Monad.Just l

pow3 :: [a] -> [ Maybe3 a ]
pow3 initLs =
  let
    pow1 = weNeedToGoDeeper initLs
    pow2 = weNeedToGoDeeper pow1
  in weNeedToGoDeeper pow2

bottomAndTop :: (Monad.Monad m) => [Cubed m a] -> ([m a], [m a])

bottomAndTop top_left =
  let
    topRight = map (fmap mu) top_left
    bottomLeft = map mu top_left
    bottomRes = map mu bottomLeft
    topRes = map mu topRight
  in (topRes, bottomRes)

testBind :: [a] -> (a -> Monad.Maybe b) -> [Monad.Maybe b]
-- ignoring the fact that monad laws say that the mapper func must
-- be just f because we want to test that we have obeyed monad laws
testBind initLs f = (Nothing >>= f) : map ((>>= f) . Monad.pure) initLs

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

instance Functor Monad.List where
  fmap f Empty = Empty
  fmap f (Cons x xs) = Cons (f x) (fmap f xs)

instance Monad.Monad Monad.List where
  mu Empty = Empty
  mu (Cons inner rest) = case inner of 
    Cons x inRest -> Cons x ( mu (Cons inRest rest) )
    Empty -> mu rest
  pure x = Cons x Empty



