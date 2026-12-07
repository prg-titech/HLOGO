{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE EmptyCase #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

-- | HLOGO programs are free monads over instruction functors. Coproducts
-- compose vocabularies, retagging supports handler-shaped rewrites, and
-- natural transformations interpret instructions.
module HLOGO.Syntax
  ( HLOGO
  , (:+:) (..)
  , VoidF
  , widen
  , narrow
  , bare
  , assocL
  , assocR
  , nested
  , (:<:) (..)
  , type (~>)
  , (▽)
  ) where

import Control.Monad.Free (Free (..), hoistFree)

-- | A free monad whose functor defines the program's vocabulary. This is
-- a synonym, so programs compose directly and handlers share one
-- representation.
type HLOGO f a = Free f a

data (f :+: g) r = Inl (f r) | Inr (g r)
infixr 6 :+:

instance (Functor f, Functor g) => Functor (f :+: g) where
  fmap h (Inl fx) = Inl (fmap h fx)
  fmap h (Inr gx) = Inr (fmap h gx)

-- | The empty instruction functor, making @VoidF :+: f@ isomorphic to @f@.
-- 'widen' and 'narrow' implement this isomorphism.
data VoidF next deriving (Functor)

-- | Add an unused empty alternative to the instruction vocabulary.
widen :: (Functor f) => Free f a -> Free (VoidF :+: f) a
widen = hoistFree Inr

-- | Remove an empty alternative added by 'widen'.
narrow :: (Functor f) => Free (VoidF :+: f) a -> Free f a
narrow (Pure a) = Pure a
narrow (Free (Inl i)) = case i of {}
narrow (Free (Inr t)) = Free (fmap narrow t)

-- | Run a coproduct-shaped rewrite on a bare program: 'widen' in,
-- rewrite, 'narrow' back off.
--
-- @
-- bare (handleForward (magnify s))                       -- scale a bare Turtle
-- bare (handleTurtle (fadeT f) . handleForward (magnify s))
-- @
--
bare :: (Functor f)
     => (forall g. (Functor g) => Free (g :+: f) a -> Free (g :+: f) a)
     -> Free f a -> Free f a
bare rewrite = narrow . rewrite . widen

-- | Reassociate a right-nested coproduct to the left without changing
-- program instructions.
assocL :: (Functor f, Functor g, Functor h)
       => Free (f :+: (g :+: h)) a -> Free ((f :+: g) :+: h) a
assocL (Pure a) = Pure a
assocL (Free (Inl e)) = Free (Inl (Inl (fmap assocL e)))
assocL (Free (Inr (Inl e))) = Free (Inl (Inr (fmap assocL e)))
assocL (Free (Inr (Inr e))) = Free (Inr (fmap assocL e))

-- | Inverse of 'assocL'.
assocR :: (Functor f, Functor g, Functor h)
       => Free ((f :+: g) :+: h) a -> Free (f :+: (g :+: h)) a
assocR (Pure a) = Pure a
assocR (Free (Inl (Inl e))) = Free (Inl (fmap assocR e))
assocR (Free (Inl (Inr e))) = Free (Inr (Inl (fmap assocR e)))
assocR (Free (Inr e)) = Free (Inr (Inr (fmap assocR e)))

-- | Apply a rewrite to the rightmost layer of a right-nested program,
-- reassociating the coproduct around it before and after the rewrite.
--
-- @
-- nested handlePolar  -- reach TurtleF under ExchangeF :+: NondetF
-- @
--
nested :: (Functor f, Functor g, Functor h)
       => (forall l. (Functor l) => Free (l :+: h) a -> Free (l :+: h) a)
       -> Free (f :+: (g :+: h)) a -> Free (f :+: (g :+: h)) a
nested rewrite = assocR . rewrite . assocL

-- | Rank-2 natural transformation.
type f ~> g = forall a. f a -> g a
infixr 1 ~>

-- | Lossless embedding of one instruction functor into another, used by
-- polymorphic smart constructors.
class (Functor sub, Functor sup) => sub :<: sup where
  inj :: sub a -> sup a

instance Functor f => f :<: f where
  inj = id

instance {-# OVERLAPPING #-} (Functor f, Functor g) => f :<: (f :+: g) where
  inj = Inl

instance {-# OVERLAPPABLE #-} (Functor f, Functor g, Functor h, f :<: g) => f :<: (h :+: g) where
  inj = Inr . inj

-- | Case-combine natural transformations for each side of a coproduct.
(▽) :: (f ~> m) -> (g ~> m) -> ((f :+: g) ~> m)
fnt ▽ gnt = \case
  Inl fx -> fnt fx
  Inr gx -> gnt gx
infixr 5 ▽
