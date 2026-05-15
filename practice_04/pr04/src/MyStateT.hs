{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE UndecidableInstances #-}

module MyStateT where

import Control.Monad (ap, liftM)
import Control.Monad.Trans (MonadTrans(..))
import Control.Monad.IO.Class (MonadIO(..))

newtype MyStateT s m a = MyStateT { runMyStateT :: s -> m (a, s) }

instance Functor m => Functor (MyStateT s m) where
    fmap :: (a -> b) -> MyStateT s m a -> MyStateT s m b
    fmap f (MyStateT m) = MyStateT $ \s -> fmap (\(a, s') -> (f a, s')) (m s)

instance (Applicative m, Monad m) => Applicative (MyStateT s m) where
    pure :: a -> MyStateT s m a
    pure x = MyStateT $ \s -> pure (x, s)
    
    (<*>) :: MyStateT s m (a -> b) -> MyStateT s m a -> MyStateT s m b    
    f <*> v = MyStateT $ \s -> do
        (g, s') <- runMyStateT f s
        (x, s'') <- runMyStateT v s'
        return (g x, s'')

instance Monad m => Monad (MyStateT s m) where
    (>>=) :: MyStateT s m a -> (a -> MyStateT s m b) -> MyStateT s m b
    m >>= k = MyStateT $ \s -> do
        (v, s') <- runMyStateT m s
        runMyStateT (k v) s'

instance MonadFail m => MonadFail (MyStateT s m) where
    fail :: String -> MyStateT s m a
    fail msg = MyStateT $ \_ -> fail msg

instance MonadTrans (MyStateT w) where
    lift :: Monad m => m a -> MyStateT w m a
    lift m = MyStateT $ \s -> do
        x <- m
        return (x, s)

instance MonadIO m => MonadIO (MyStateT s m) where
    liftIO = lift . liftIO

state :: Monad m => (s -> (a, s)) -> MyStateT s m a
state f = MyStateT $ return . f

get :: Monad m => MyStateT s m s
get = state $ \s -> (s, s)

put :: Monad m => s -> MyStateT s m ()
put s = state $ \_ -> ((), s)

modify :: Monad m => (s -> s) -> MyStateT s m ()
modify f = state $ \s -> ((), f s)

runState :: Monad m => MyStateT s m a -> s -> m (a, s)
runState = runMyStateT

evalState :: Monad m => MyStateT s m a -> s -> m a
evalState m s = do
    (a, _) <- runMyStateT m s
    return a

execState :: Monad m => MyStateT s m a -> s -> m s
execState m s = do
    (_, s') <- runMyStateT m s
    return s'
