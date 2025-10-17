{-# LANGUAGE NoImplicitPrelude #-}
{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}
{-# HLINT ignore "Use tuple-section" #-}
{-# HLINT ignore "Use const" #-}
{-# HLINT ignore "Use when" #-}
{-# HLINT ignore "Use id" #-}

module Monads where 

  import Data.Kind
  import Data.Bool

  class Monad (m :: Type -> Type) where 
    return :: a -> m a 
    (>>=) :: m a -> (a -> m b) -> m b 

  newtype State σ α = State { runState :: σ -> (α, σ) }

  instance Monad (State σ) where 
    return v = State (\s -> (v, s))
    State m >>= k = State (\s -> let (a, s') = m s in 
                                          runState (k a) s' )

  get :: () -> State σ σ
  get () = State (\s -> (s, s))

  put :: σ -> State σ ()
  put s = State (\_ -> ((), s))

  -- Monads allow sequencing
  seq :: Monad m => m a -> m b -> m (a, b)
  seq m n = m >>= \x -> n >>= \y -> return (x, y)

  -- Monads allow for dynamic dataflow, where the result 
  -- of one computation is piped into the input of another
  dflow :: State Bool ()
  dflow = get () >>= \s -> put(not s)

  -- Monads allow for dynamic control flow, where the result
  -- of one computation determines the next computation 
  -- This means the set of effects performed by a computation
  -- cannot be determined in advance.
  cflow :: State Bool ()
  cflow = get () >>= \s -> if s then put s else return ()

  -- Higher order
  horder :: State σ (State σ τ) -> State σ τ
  horder m = m >>= \n -> n 
