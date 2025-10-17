{-# LANGUAGE NoImplicitPrelude #-}
{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}

{-# HLINT ignore "Use tuple-section" #-}
{-# HLINT ignore "Use const" #-}
{-# HLINT ignore "Use when" #-}
{-# HLINT ignore "Use id" #-}
{-# HLINT ignore "Use >=>" #-}

module Arrows where

  import Data.Bool
  import Data.Kind
  import Data.Function
  import Monads
  import Data.Either
  
  -- An arrow r a b is a computation that expects an a, and when given
  -- one, will compute a b, performing some effects along the way

  -- arr acts like return, creating a computation from a pure value
  -- (but only at function types)

  -- The key difference between >>> and >>= is seen in their second
  -- arguments (right operands).
  --   (>>=) :: m a   -> (a -> m b) -> m b
  --   (>>>) :: r a b -> r b c      -> r a c
  -- >>= takes a computation constructor of type (a -> m b).
  -- Depending on the a, this can produce different computations m b.
  -- Hence, monads allow for dynamic control flow.
  -- In contrast, >>> takes a computation of type r b c.
  -- The result of the first computation cannot be used to determine
  -- the second computation.

  -- First is necessary to pass through values that are not
  -- used by intermediate computations. E.g. in the monad case
  -- m >>= \x -> n >>= \y -> return (x, y)
  -- This is done naturally by >>= because the type of >>= is
  -- (>>=) : m a -> (a -> m b) -> m b
  -- Where, in particular, the second argument is a regular
  -- function a -> m b. It can therefore be a lambda
  -- \x: a -> e. x is then in scope for future computations
  -- meaning it can be accessed even if discarded by
  -- intermediate computations.
  -- For >>>, the second argument is of type r b c, which
  -- is not a lambda.

  class Arrow (r :: Type -> Type -> Type) where
    arr   :: (a -> b) -> r a b
    (>>>) :: r a b -> r b c -> r a c
    first :: r a b -> r (a, c) (b, c)

  -- Some useful operators: second, (***), and (&&&), which
  -- can be built out of the defined operators above. 
  swap :: (a, b) -> (b, a)
  swap (x, y) = (y, x)

  dup :: a -> (a, a)
  dup x = (x, x)

  second :: Arrow r => r a b -> r (c, a) (c, b)
  second f = arr swap -- of type r (c, a) (a, c)
        >>> first f  -- of type r (a, c) (b, c)
        >>> arr swap -- of type r (b, c) (c, b)

  (***) :: Arrow r => r a b -> r c d -> r (a, c) (b, d)
  f *** g = first f >>> second g

  (&&&) :: Arrow r => r a b -> r a c -> r a (b, c)
  f &&& g = arr dup -- r a (a, a)
        >>> (f *** g)  -- r (a, a) r (b, c)

  -- The regular function arrow is an instance of Arrow 

  instance Arrow (->) where
    arr = id
    f >>> g = g . f
    first f (x, y) = (f x, y)

  -- A type for effectful two phase computations 
  -- where m is the monad of the static phase
  -- and n is the monad of the dynamic phase 
  -- Only dynamic computations can depend on the 
  -- input to the arrow, a. 
  -- Example: parsers.
  -- In the static phase, we create a parser of type a -> n b.
  -- In the dynamic phase, we pass the parser something of type a. 
  -- The construction of a parser cannot depend on a. 

  -- arr: takes a function and lifts it into a two stage computation
  -- >>>: Creates a computation that first statically processes f, 
  --      obtaining the dynamic part d1, then statically 
  --      processes g, obtaining the dynamic part d2,
  --      then creates a dynamic computation that first performs
  --      d1, and then performs d2. 

  -- first: Given a computation f with a static part and a dynamic
  --        part, we first compute the static part, obtaining
  --        the dynamic part d. We can then apply d to the 
  --        first element of the input, passing the second along.

  newtype TwoPhase (m :: Type -> Type) (n :: Type -> Type) a b 
    = TwoPhase { runTwoPhase :: m (a -> n b) } 

  instance (Monad m, Monad n) => Arrow (TwoPhase m n) where
    arr f   = TwoPhase (return (return . f))
    TwoPhase f >>> TwoPhase g = TwoPhase (
      f >>= \d1 -> -- (a -> n b)
        g >>= \d2 -> -- (b -> n c)
        return (\x -> d1 x >>= d2)
      )
    first (TwoPhase f) = TwoPhase (
      f >>= \d -> 
        return (\(x, y) -> d x >>= \z -> return (z, y))) 

  newtype Kleisli (n :: Type -> Type) a b 
    = Kleisli { runKleisli :: a -> n b }   

  instance (Monad n) => Arrow (Kleisli n) where 
    arr f = Kleisli (return . f)
    (>>>) :: Monad n => Kleisli n a b -> Kleisli n b c -> Kleisli n a c
    Kleisli f >>> Kleisli g = Kleisli (\a -> f a >>= g)
    first (Kleisli f) = Kleisli (\(a, c) -> f a >>= \b -> return (b, c))

  getArrow :: Kleisli (State σ) () σ
  getArrow = Kleisli get 

  putArrow :: Kleisli (State σ) σ ()
  putArrow = Kleisli put 

  -- Arrows allow sequencing
  seq :: (Arrow r) => r () a -> r () b -> r () (a, b)
  seq p q = p &&& q  

  -- Arrows allow for dataflow, but not control flow
  dflow :: Kleisli (State Bool) () () 
  dflow = getArrow >>> arr not >>> putArrow

  -- To allow for control flow, we need to allow a 
  -- branching combinator for arrows 

  -- The left branching combinator either applies a function
  -- or passes the input through unchanged. 
  class Arrow r => ArrowChoice r where 
    left :: r a b -> r (Either a c) (Either b c) 
  
  instance Monad m => ArrowChoice (Kleisli m) where 
    left (Kleisli f) = Kleisli branch where 
      branch (Left x) = f x >>= \v -> return (Left v)
      branch (Right y) = return (Right y)
    

  cflow :: Kleisli (State Bool) () (Either () ())
  cflow = getArrow >>> arr (\v -> if v then Left v else Right ()) >>> left putArrow