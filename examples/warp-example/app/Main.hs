module Main (main) where

import System.Environment (getArgs)
import System.Exit (die)

import Example.Warp (serve)

main :: IO ()
main =
    getArgs >>= \case
        [path] -> serve path
        _ -> die "usage: warp-example CONFIG.toml  (see examples/warp-example/example.toml)"
