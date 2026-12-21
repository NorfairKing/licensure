{-# LANGUAGE LambdaCase #-}

-- | What the e2e checks read from the environment, because sydtest takes the
-- command line.
module Licensure.E2EEnvironment (requireEnv) where

import System.Environment (lookupEnv)
import System.Exit (die)

-- | The value of an environment variable that nix sets for an e2e check,
-- which stops the program, naming the variable, where it is not set.
requireEnv :: String -> IO String
requireEnv name =
  lookupEnv name >>= \case
    Just value -> pure value
    Nothing -> die (unwords ["The environment variable", name, "is not set."])
