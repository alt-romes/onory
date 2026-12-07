{-# LANGUAGE ImplicitPrelude, NoRebindableSyntax, NoExtendedDefaultRules #-}
module Harness where

import Control.Concurrent
import Control.Monad
import Control.Monad.Reader
import Data.IORef
import Test.Tasty.HUnit

import System.Distributed.Core (doIO, host)
import System.Distributed.Free (Host, System)
import System.Distributed.Interpret

node :: Int -> System a -> IO ()
node port sys = void $ runCore (conf port) (interpSystem sys)

nodeCore :: Int -> System a -> IO CoreData
nodeCore port sys = do
  v <- newEmptyMVar
  _ <- runCore (conf port) (interpSystem sys >> ask >>= liftIO . putMVar v)
  readMVar v

conf :: Int -> SysConf
conf port = SysConf{verbosity = -1, hostname = "127.0.0.1", port}

localhost :: Int -> Host
localhost = host "127.0.0.1"

handlerContexts :: CoreData -> IO [String]
handlerContexts cd = foldMap (map (show . fst)) <$> readIORef cd.handlers

newLog :: IO (IORef [a])
newLog = newIORef []

record :: IORef [a] -> a -> System ()
record l x = doIO $ atomicModifyIORef' l \xs -> (xs ++ [x], ())

eventually :: Int -> IO Bool -> IO Bool
eventually ms cond = do
  ok <- cond
  if ok || ms <= 0 then pure ok else threadDelay 50000 >> eventually (ms - 50) cond

assertEventually :: String -> Int -> IO Bool -> Assertion
assertEventually msg ms cond = eventually ms cond >>= assertBool msg
