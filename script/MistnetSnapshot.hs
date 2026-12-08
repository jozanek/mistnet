{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}

-- | The snapshot of mistnet as an hdb script. mistnet does not compile this
-- module. It loads the module into @hdb cli@, which compiles it against the
-- hdb script API (module "GHC.Debugger.Script"), and calls
-- 'mistnetSnapshot'.
--
-- The function writes one JSON object per line to the events file. It does
-- not print to stdout: there, the output of the program and the prompts of
-- hdb mix.
module MistnetSnapshot (mistnetSnapshot) where

import Control.Exception (SomeException, displayException, fromException, try)
import Control.Monad (void)
import Data.Char (ord)
import Data.List (intercalate)
import GHC.Debugger.Script
import Numeric (showHex)
import Prelude hiding (break, print)

-- | A breakpoint: the file relative to the project folder, the line, the
-- number of hits to skip, and the condition.
type Spec = (FilePath, Int, Maybe Int, Maybe String)

-- | Arguments: the events file, the breakpoints, the exception stops (0:
-- none, 1: uncaught exceptions, 2: all exceptions), the expressions, the
-- largest number of stops, and the arguments of the program.
mistnetSnapshot :: FilePath -> [Spec] -> Int -> [String] -> Int -> [String] -> Script ()
mistnetSnapshot events specs exceptions exprs maxStops args = do
  emit [("event", str "ready")]
  result <- tryScript $ do
    case exceptions of
      1 -> void (breakWith OnUncaughtExceptionsBreak)
      2 -> void (breakWith OnExceptionsBreak)
      _ -> pure ()
    mapM_ setBreakpoint (zip [0 :: Int ..] specs)
    go 1 =<< runWith args
  case result of
    Left e -> emit [("event", str "end"), ("kind", str "failed"), ("message", str (displayException e))]
    Right () -> pure ()
  where
    emit fields = liftIO (appendFile events (object fields ++ "\n"))

    setBreakpoint (i, (file, line, skip, condition)) = do
      bp <- moduleBreak file line Nothing
      BreakResult found <- breakWithOpts bp defaultBreakOpts {breakHitCount = skip, breakCondition = condition}
      emit (("event", str "breakpoint") : ("index", show i) : breakFields found)

    breakFields = \case
      BreakFound _ _ sp -> [("verified", "true"), ("line", show sp.startLine)]
      BreakFoundNoLoc _ -> [("verified", "true")]
      ManyBreaksFound (b : _) -> breakFields b
      _ -> [("verified", "false")]

    go :: Int -> Exec -> Script ()
    go n = \case
      Completed _ -> emit [("event", str "end"), ("kind", str "finished")]
      ExceptionThrown e ->
        emit [("event", str "end"), ("kind", str "uncaught"), ("value", str e.val), ("type", str e.type_)]
      Stopped b -> do
        stop b
        if n >= maxStops
          then emit [("event", str "end"), ("kind", str "stoplimit")]
          else go (n + 1) =<< continue

    stop b = do
      (exception, problems1) <- case b.breakId of
        Just _ -> pure ([], [])
        Nothing ->
          tryScript (sendSync (GetExceptionInfo b.breakThread)) >>= \case
            Right (GotExceptionInfo info) -> pure ([("exception", exceptionObject info)], [])
            Right _ -> pure ([], ["unexpected reply to GetExceptionInfo"])
            Left e -> pure ([], [displayException e])
      (frames, problems2) <-
        tryScript backtrace >>= \case
          Right (Backtrace fs) -> pure (map frameObject fs, [])
          Left e -> pure ([], [displayException e])
      (locals, problems3) <-
        tryScript variables >>= \case
          Right (Variables _ vr) -> pure (map varObject (variableResultToList vr), [])
          Left e -> pure ([], [displayException e])
      values <- mapM evalOne exprs
      emit $
        [("event", str "stop"), ("reason", str (maybe "exception" (const "breakpoint") b.breakId))]
          ++ exception
          ++ [ ("frames", array frames)
             , ("locals", array locals)
             , ("values", array values)
             , ("problems", array (map str (problems1 ++ problems2 ++ problems3)))
             ]

    evalOne e =
      tryScript (print e) >>= \case
        Right (Completed v) -> pure (object [("expr", str e), ("value", str v.val), ("type", str v.type_)])
        Right (ExceptionThrown x) -> pure (object [("expr", str e), ("value", str x.val), ("type", str x.type_)])
        Right (Stopped _) -> pure (object [("expr", str e), ("problem", str "the evaluation stopped at a breakpoint")])
        -- hdb's DAP adapter sends this message as the value, with no type.
        Left err
          | Just (DebuggeeEvalAborted message) <- fromException err ->
              pure (object [("expr", str e), ("value", str message), ("type", str "")])
          | otherwise -> pure (object [("expr", str e), ("problem", str (displayException err))])

    frameObject f =
      object
        [ ("name", str f.name)
        , ("path", str (unAbs f.sourceSpan.file))
        , ("line", show f.sourceSpan.startLine)
        , ("column", show f.sourceSpan.startCol)
        ]

    varObject v =
      object [("name", str v.varName), ("type", str v.varType), ("value", str v.varValue)]

    -- The same fields as hdb's DAP adapter sends in its exceptionInfo reply.
    exceptionObject info =
      object
        [ ("id", str (if null info.exceptionInfoTypeName then "Exception" else info.exceptionInfoTypeName))
        , ("description", if null info.exceptionInfoMessage then "null" else str info.exceptionInfoMessage)
        , ("stackTrace", maybe "null" str info.exceptionInfoContext)
        ]

-- | Catch every exception of a script action.
tryScript :: Script a -> Script (Either SomeException a)
tryScript (Script m) = Script (try . m)

object :: [(String, String)] -> String
object fields = "{" ++ intercalate "," [str k ++ ":" ++ v | (k, v) <- fields] ++ "}"

array :: [String] -> String
array xs = "[" ++ intercalate "," xs ++ "]"

-- | A JSON string.
str :: String -> String
str s = "\"" ++ concatMap escape s ++ "\""
  where
    escape c
      | c == '"' = "\\\""
      | c == '\\' = "\\\\"
      | c == '\n' = "\\n"
      | c < ' ' = "\\u" ++ replicate (4 - length hex) '0' ++ hex
      | otherwise = [c]
      where
        hex = showHex (ord c) ""
