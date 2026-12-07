module Main (main) where

import System.Environment (getArgs)
import System.Exit (die)

import Example.Servant (runService)

main :: IO ()
main =
    getArgs >>= \case
        [path] -> runService path
        _ -> die "usage: servant-example CONFIG.toml  (see examples/warp-example/example.toml)"
