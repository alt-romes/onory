{-# LANGUAGE ImplicitPrelude, NoRebindableSyntax, NoExtendedDefaultRules #-}
module RuntimeTests (runtimeTests) where

import Control.Concurrent (threadDelay)
import Control.Monad (replicateM_)
import Data.IORef
import Data.List (sort)
import Test.Tasty
import Test.Tasty.ExpectedFailure
import Test.Tasty.HUnit

import System.Distributed.Core hiding (print, trace, get, modify)
import System.Distributed.Free (Event, Host)
import System.Distributed.Interpret
import System.Distributed.Prelude (Binary, Generic)
import Harness

data Blob = Blob { to :: Host, bytes :: String } deriving (Generic, Binary)
data Ping = Ping { to :: Host } deriving (Generic, Binary)
newtype T = T { time :: Int }

ping :: Event ()
ping = indication "ping"

runtimeTests :: TestTree
runtimeTests = testGroup "runtime"
  [ testCase "large messages are delivered" do
      l <- newLog
      node 42001 $ upon receive \Blob{bytes} -> record l (length bytes)
      node 42002 $ trigger send Blob{to = localhost 42001, bytes = replicate 100000 'x'}
      assertEventually "message was not delivered" 3000 $ (== [100000]) <$> readIORef l

  , testCase "channel event handlers only run on their own event" do
      l <- newLog
      node 42003 do
        upon inConnUp \_ -> record l ()
        trigger send Ping{to = localhost 1}
      threadDelay 1000000
      xs <- readIORef l
      assertBool "inConnUp handler ran on an outConnFailed event" (null xs)

  , testCase "exit inside a handler removes the protocol's handlers" do
      cd <- nodeCore 42004 do
        _ <- protocol @"p" (upon ping \() -> exit)
        trigger ping ()
      threadDelay 500000
      ctxs <- handlerContexts cd
      assertBool ("handlers left behind: " ++ show ctxs) ("p" `notElem` ctxs)

  , testCase "exit inside a protocol keeps other protocols' handlers" do
      l <- newLog
      node 42005 do
        upon ping \() -> record l ()
        _ <- protocol @"p" exit
        trigger ping ()
      assertEventually "top-level handler was removed" 1000 $ (== [()]) <$> readIORef l

  , testCase "a timer set up right after cancel still fires" do
      l <- newLog
      node 42006 do
        upon timer \T{} -> record l ()
        replicateM_ 200 (upon ping pure)
        replicateM_ 500 (trigger ping ()) -- put some message load
        setup oneshot timer T{time = 1000}
        cancel (timer @T) -- cancel now
        setup oneshot timer T{time = 1200} -- these should not be cancelled! they were added after cancel
      threadDelay 2000000
      xs <- readIORef l
      xs @?= [()]

  , testCase "a request over the network runs each handler once" do
      l <- newLog
      let req = request @Int "once"
      node 42009 do
        upon req \x -> record l ("h1", x)
        upon req \x -> record l ("h2", x)
      runRequest 42010 req 7 (localhost 42009)
      threadDelay 1500000
      xs <- readIORef l
      sort xs @?= [("h1", 7), ("h2", 7)]

  , testCase "timer cancel handlers are removed once the timer fired" do
      l <- newLog
      cd <- nodeCore 42011 do
        upon timer \T{} -> record l ()
        setup oneshot timer T{time = 10}
      threadDelay 500000
      ctxs <- handlerContexts cd
      length ctxs @?= 1
  ]
