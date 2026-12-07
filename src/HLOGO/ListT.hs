{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE UndecidableInstances #-}

-- | A minimal list transformer. Unlike @WriterT w []@, composing this
-- transformer over 'Writer' shares one log across branches and appends
-- entries in execution order.
module HLOGO.ListT
  ( ListT (..)
  ) where

import Control.Applicative (Alternative (..))
import Control.Monad (MonadPlus (..), ap)
import Control.Monad.Writer.Class (MonadWriter (..))

newtype ListT m a = ListT { runListT :: m [a] }

instance (Functor m) => Functor (ListT m) where
  fmap f (ListT m) = ListT (fmap (map f) m)

instance (Monad m) => Applicative (ListT m) where
  pure a = ListT (pure [a])
  (<*>) = ap

instance (Monad m) => Monad (ListT m) where
  ListT m >>= f = ListT $ do
    xs <- m
    concat <$> mapM (runListT . f) xs

instance (Monad m) => Alternative (ListT m) where
  empty = ListT (pure [])
  ListT a <|> ListT b = ListT ((++) <$> a <*> b)

instance (Monad m) => MonadPlus (ListT m)

instance (MonadWriter w m) => MonadWriter w (ListT m) where
  tell w = ListT (tell w >> pure [()])
  listen (ListT m) = ListT $ do
    (xs, w) <- listen m
    pure (map (\x -> (x, w)) xs)
  pass (ListT m) = ListT . pass $ do
    xs <- m
    pure (map fst xs, foldr (.) id (map snd xs))
