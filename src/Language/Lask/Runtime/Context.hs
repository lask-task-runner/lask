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
    endRuntime,
    Sessions (..),
  )
where

import Data.IORef (IORef, newIORef)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Language.Lask.Access (AccessSet)
import Language.Lask.Runtime.CancelScope (Scopes, newScopes)
import Language.Lask.Runtime.Egress (Placements, newPlacements, removeEgress)
import Language.Lask.Runtime.ProcessStop (Processes, newProcesses)
import Language.Lask.Runtime.Secrets (SecretRegistry, newSecretRegistry)

data Runtime = Runtime
  { -- | The values masked in what the run writes out (spec 12.8).
    runtimeSecrets :: SecretRegistry,
    -- | The cancellation scopes of @timeout@, @async@ and the run
    -- itself (spec 6.3, 11.12, 15.7).
    runtimeScopes :: Scopes,
    -- | The sessions of @with_container@ whose body has not returned
    -- (spec 15.5).
    runtimeSessions :: Sessions,
    -- | The processes the run's commands and file operations started
    -- that are running, which stopping at once kills (spec 8.7, 11.12).
    runtimeProcesses :: Processes,
    -- | The egress proxies and their networks the run made, by the
    -- entries they forward (spec 10.12).
    runtimePlacements :: Placements
  }

-- | The container of each open session, with what it was given, as the
-- guard read it when the container was started (spec 10.11): a command
-- run in the session reaches what the container does. A session value
-- can outlive its body (returned from it, or held by a computation it
-- started), and a command run with it then is told apart from one
-- whose container stopped on its own by its name being gone from here.
newtype Sessions = Sessions (IORef (Map Text (Either Text AccessSet)))

-- | The state of a new run: nothing registered yet.
newRuntime :: IO Runtime
newRuntime = Runtime <$> newSecretRegistry <*> newScopes <*> (Sessions <$> newIORef Map.empty) <*> newProcesses <*> newPlacements

-- | What a run leaves outside the process is removed when it ends,
-- however it ends: the networks and proxies of egress (spec 10.12).
-- What a run that cannot get here left is removed by the reaper
-- (11.12).
endRuntime :: Runtime -> IO ()
endRuntime = removeEgress . runtimePlacements
