module Main (main) where

import System.Directory (getCurrentDirectory)
import System.FilePath ((</>))
import Test.Tasty

import Figment.Test.Adversarial qualified as Adversarial
import Figment.Test.AuditFixes qualified as AuditFixes
import Figment.Test.Cli qualified as Cli
import Figment.Test.Conformance qualified as ConformanceTests
import Figment.Test.Decode qualified as Decode
import Figment.Test.Directory qualified as Directory
import Figment.Test.Docs qualified as DocTests
import Figment.Test.Env qualified as Env
import Figment.Test.Errors qualified as Errors
import Figment.Test.Figment qualified as Figment
import Figment.Test.Hardening qualified as Hardening
import Figment.Test.MergeLaws qualified as MergeLaws
import Figment.Test.Partial qualified as Partial
import Figment.Test.Providers qualified as Providers
import Figment.Test.Schema qualified as SchemaTests
import Figment.Test.Stress qualified as Stress
import Figment.Test.Tutorial qualified as Tutorial
import System.Environment.Blank qualified as Blank

main :: IO ()
main = do
    -- resolved before any test runs: Jail changes the working directory
    root <- getCurrentDirectory
    goldenDir <- (</> ("test" </> "golden")) <$> getCurrentDirectory
    -- before any test runs, so that every jail snapshot contains it (see Hardening)
    Blank.setEnv "FIGMENT_HARDENING_EMPTY" "" True
    defaultMain $
        testGroup
            "figment"
            [ MergeLaws.tests
            , Figment.tests
            , Decode.tests
            , Partial.tests
            , Providers.tests
            , Env.tests
            , Cli.tests
            , Errors.tests goldenDir
            , Adversarial.tests
            , Hardening.tests
            , AuditFixes.tests
            , Stress.tests
            , SchemaTests.tests
            , ConformanceTests.tests
            , Directory.tests
            , DocTests.tests root
            , Tutorial.tests
            ]
