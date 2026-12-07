{-# LANGUAGE ImplicitPrelude, NoRebindableSyntax #-}
module Main (main) where

import Test.Tasty

import RuntimeTests

main :: IO ()
main = defaultMain runtimeTests
