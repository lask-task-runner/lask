-- | The state one run of a program keeps while it runs (issue #285).
--
-- The host makes a 'Runtime' for each run and gives it to everything
-- that run uses: the evaluator ('Language.Lask.Runtime.Eval.mkRtCtx')
-- and the command, file and session runners of
-- "Language.Lask.Runtime.Environment". Nothing in it is shared with
-- another run in the same process, so an embedded program, the REPL
-- and the tests can run several programs side by side. The lask CLI
-- makes one per command, as it runs one program per process.
module Language.Lask.Runtime.Context
  ( Runtime (..),
    newRuntime,
  )
where

import Language.Lask.Runtime.Secrets (SecretRegistry, newSecretRegistry)

data Runtime = Runtime
  { -- | The values masked in what the run writes out (spec 12.8).
    runtimeSecrets :: SecretRegistry
  }

-- | The state of a new run: nothing registered yet.
newRuntime :: IO Runtime
newRuntime = Runtime <$> newSecretRegistry
