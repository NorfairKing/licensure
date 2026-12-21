module Licensure.E2EEnvironmentSpec (spec) where

import Licensure.E2EEnvironment
import System.Environment (setEnv)
import System.Exit (ExitCode (..))
import Test.Syd

spec :: Spec
spec =
  describe "requireEnv" $ do
    it "gives the value of a variable that is set" $ do
      setEnv "LICENSURE_E2E_ENVIRONMENT_SPEC_SET" "value"
      requireEnv "LICENSURE_E2E_ENVIRONMENT_SPEC_SET" `shouldReturn` "value"
    it "stops the program on a variable that is not set" $
      requireEnv "LICENSURE_E2E_ENVIRONMENT_SPEC_UNSET" `shouldThrow` (== ExitFailure 1)
