{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Z3, which lask links (doc/development.md), asked about a script of
-- SMT-LIB 2 (spec 4.7). Only Z3's text interface is used: a script is
-- read by a fresh context, so that one query never sees another, and a
-- resource limit rather than a clock bounds the work, so that the same
-- script is answered the same way on every machine.
module Language.Lask.Prover.Z3
  ( Answer (..),
    solve,
    solveLimited,
    solveIO,
    z3Version,
    resourceLimit,
  )
where

import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Exception (bracket, evaluate)
import qualified Data.ByteString as BS
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as T
import Foreign.C.String (CString)
import Foreign.C.Types (CUInt (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (FunPtr, Ptr, nullFunPtr, nullPtr)
import Foreign.Storable (peek)
import Language.Lask.Prover.Smt (values)
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import System.IO.Unsafe (unsafePerformIO)

-- | What Z3 answers of a script that ends in @(check-sat)@: that its
-- assertions cannot all hold, a model under which they do, as the
-- values @(get-value ...)@ gives of the terms asked for, or that it
-- could not tell within the resource limit.
data Answer
  = Unsat
  | Sat [(Text, Text)]
  | Unknown Text
  deriving (Show, Eq)

data Config

data Context

foreign import ccall unsafe "Z3_mk_config" z3MkConfig :: IO (Ptr Config)

foreign import ccall unsafe "Z3_del_config" z3DelConfig :: Ptr Config -> IO ()

foreign import ccall unsafe "Z3_set_param_value" z3SetParamValue :: Ptr Config -> CString -> CString -> IO ()

foreign import ccall unsafe "Z3_mk_context" z3MkContext :: Ptr Config -> IO (Ptr Context)

foreign import ccall unsafe "Z3_del_context" z3DelContext :: Ptr Context -> IO ()

foreign import ccall unsafe "Z3_set_error_handler" z3SetErrorHandler :: Ptr Context -> FunPtr (Ptr Context -> CUInt -> IO ()) -> IO ()

foreign import ccall unsafe "Z3_get_error_code" z3GetErrorCode :: Ptr Context -> IO CUInt

-- Safe: a script may take a while, and other threads go on meanwhile.
foreign import ccall safe "Z3_eval_smtlib2_string" z3EvalSmtlib2String :: Ptr Context -> CString -> IO CString

foreign import ccall unsafe "Z3_get_version" z3GetVersion :: Ptr CUInt -> Ptr CUInt -> Ptr CUInt -> Ptr CUInt -> IO ()

-- | The resource limit of one script: Z3's own count of the work it
-- does, which, unlike time, does not depend on the machine.
resourceLimit :: Int
resourceLimit = 2000000

-- | The version of the Z3 linked in, as @5.3.3@.
z3Version :: Text
z3Version = unsafePerformIO $
  alloca $ \ma -> alloca $ \mi -> alloca $ \b -> alloca $ \r -> do
    z3GetVersion ma mi b r
    parts <- mapM peek [ma, mi, b]
    pure (T.intercalate "." (map (T.pack . show) parts))
{-# NOINLINE z3Version #-}

-- | One query at a time: what Z3 keeps between contexts is not
-- something lask relies on being safe to share.
z3Lock :: MVar ()
z3Lock = unsafePerformIO (newMVar ())
{-# NOINLINE z3Lock #-}

-- | 'solveIO' as a function: the same script is answered the same way
-- (the module comment), so a query is as pure as what it asks.
solve :: Text -> [Text] -> Answer
solve = solveLimited resourceLimit

-- | 'solve' within another resource limit.
solveLimited :: Int -> Text -> [Text] -> Answer
solveLimited limit script terms = unsafePerformIO (solveIO' limit script terms)
{-# NOINLINE solveLimited #-}

-- | Ask Z3 whether the assertions of a script can all hold, and, when
-- they can, the values of the terms given. With @LASK_PROVER_TRACE@
-- naming a directory, each script is also written there with its
-- answer (doc/development.md).
solveIO :: Text -> [Text] -> IO Answer
solveIO = solveIO' resourceLimit

solveIO' :: Int -> Text -> [Text] -> IO Answer
solveIO' limit script terms = do
  -- The script and terms are evaluated before the lock is taken: they
  -- can be made of what another query answered, which takes it too.
  _ <- evaluate (T.length script + sum (map T.length terms))
  withMVar z3Lock $ \_ -> solveLocked limit script terms

solveLocked :: Int -> Text -> [Text] -> IO Answer
solveLocked limit script terms = do
  answer <- bracket open z3DelContext ask
  tracing <- lookupEnv "LASK_PROVER_TRACE"
  case tracing of
    Just dir | not (null dir) -> do
      n <- atomicModifyIORef' traceCount (\k -> (k + 1, k))
      T.writeFile (dir </> ("query-" <> show n <> ".smt2")) (whole <> "; " <> T.pack (show answer) <> "\n")
    _ -> pure ()
  pure answer
  where
    whole = "(set-option :rlimit " <> T.pack (show limit) <> ")\n" <> script <> "\n(check-sat)\n"
    open = bracket z3MkConfig z3DelConfig $ \cfg -> do
      BS.useAsCString "model" $ \k -> BS.useAsCString "true" $ \v -> z3SetParamValue cfg k v
      z3MkContext cfg
    ask ctx = do
      -- With no handler, an error is recorded rather than ending the
      -- process, and the script's output says what it was.
      z3SetErrorHandler ctx nullFunPtr
      out <- eval ctx whole
      code <- z3GetErrorCode ctx
      case T.strip out of
        _ | code /= 0 -> pure (Unknown ("Z3 failed: " <> out))
        "unsat" -> pure Unsat
        "sat"
          | null terms -> pure (Sat [])
          | otherwise -> do
              vals <- eval ctx ("(get-value (" <> T.unwords terms <> "))")
              pure (Sat (zip terms (values vals)))
        "unknown" -> do
          why <- eval ctx "(get-info :reason-unknown)"
          pure (Unknown (T.strip why))
        other -> pure (Unknown other)
    eval ctx t =
      BS.useAsCString (TE.encodeUtf8 t) $ \s -> do
        r <- z3EvalSmtlib2String ctx s
        if r == nullPtr then pure "" else TE.decodeUtf8Lenient <$> BS.packCString r

-- | How many scripts have been traced, to name the next.
traceCount :: IORef Int
traceCount = unsafePerformIO (newIORef 0)
{-# NOINLINE traceCount #-}
