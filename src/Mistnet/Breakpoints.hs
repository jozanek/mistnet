{-# LANGUAGE OverloadedStrings #-}

-- | The breakpoints of a run: their syntax, the paths of their files, and
-- the requests that set them in hdb. The rules are in one place:
--
-- * The syntax is @FILE:LINE [skip N] [if CONDITION]@. 'parseBreakpointSpec'
--   and 'renderBreakpointSpec' read and write it.
-- * A @setBreakpoints@ request replaces all breakpoints of its source. So
--   mistnet groups the breakpoints by the real path of the file, and the
--   last request for a file has all of them. The text of the path can
--   differ: @app/Main.hs@ and its absolute path name the same file.
-- * hdb sends no reply, one or several for one breakpoint, and a reply has
--   no link to its breakpoint. So mistnet first sends each breakpoint of a
--   file alone: all replies to this request are for this breakpoint.
-- * hdb compares paths as text (hdb issue #422). So mistnet tries each form
--   of the path of a file until hdb shows that it knows the file: it verifies
--   a breakpoint, or it sends no reply for one. When no form shows this, a
--   breakpoint in a file outside the project folder gets a 'PathHint'.
-- * hdb keeps one breakpoint for each place where it can stop: the last one.
--   So mistnet compares the places in the replies, and marks a breakpoint
--   when a later one has its place.
-- * A connection to hdb has one 'Breakpoints' value. It keeps the files where
--   hdb has breakpoints, and a later call removes the breakpoints of these
--   files.
module Mistnet.Breakpoints
  ( -- * Syntax
    parseBreakpointSpec
  , renderBreakpointSpec

    -- * Setting
  , Breakpoints
  , newBreakpoints
  , replaceBreakpoints
  ) where

import Control.Monad (forM, forM_, void, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT, throwE, withExceptT)
import Data.Aeson (Value, object, (.=))
import Data.Char (isDigit, isSpace)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.List (nub, sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, mapMaybe, maybeToList)
import Data.Text (Text)
import Data.Text qualified as T
import Mistnet.Dap.Client (Client, replyTimeout, request)
import Mistnet.Dap.Message (BreakpointResult (..), fieldOf)
import Mistnet.Run.Types
import System.Directory (canonicalizePath)
import System.FilePath (isAbsolute, joinPath, normalise, splitDirectories, takeFileName, (</>))

-- | Read a breakpoint in the form @FILE:LINE [skip N] [if CONDITION]@, for
-- example @src/Main.hs:12 skip 2 if n > 3@. FILE is relative to the project
-- folder, or an absolute path. "skip N" skips the first N hits. CONDITION
-- is a Haskell expression.
parseBreakpointSpec :: Text -> Either Text BreakpointSpec
parseBreakpointSpec text = do
  let (location, rest) = T.break isSpace (T.strip text)
  (file, line) <- parseLocation location
  (skip, afterSkip) <- parseSkip (T.strip rest)
  condition <- parseCondition afterSkip
  pure (BreakpointSpec (T.unpack file) line condition skip)
  where
    bad why =
      Left $
        "cannot read the breakpoint \""
          <> text
          <> "\": "
          <> why
          <> ". Use FILE:LINE [skip N] [if CONDITION], for example src/Main.hs:12 skip 2 or src/Main.hs:12 if n > 3"
    parseLocation location =
      case T.breakOnEnd ":" location of
        (prefix, digits)
          | T.length prefix > 1
          , not (T.null digits)
          , T.all isDigit digits
          , n <- read (T.unpack digits)
          , n >= 1 ->
              Right (T.dropEnd 1 prefix, n)
        _ -> bad "it does not start with FILE:LINE"
    parseSkip rest =
      case T.stripPrefix "skip " rest of
        Nothing -> Right (Nothing, rest)
        Just afterWord ->
          let (digits, more) = T.span isDigit (T.stripStart afterWord)
           in if T.null digits
                then bad "skip needs a number"
                else Right (Just (read (T.unpack digits)), T.strip more)
    parseCondition rest
      | T.null rest = Right Nothing
      | Just condition <- T.stripPrefix "if " rest
      , not (T.null (T.strip condition)) =
          Right (Just (T.strip condition))
      | otherwise = bad ("\"" <> rest <> "\" is not skip N or if CONDITION")

-- | A breakpoint in the syntax of 'parseBreakpointSpec'.
renderBreakpointSpec :: BreakpointSpec -> Text
renderBreakpointSpec spec =
  T.pack (breakpointFile spec)
    <> ":"
    <> tshow (breakpointLine spec)
    <> maybe "" ((" skip " <>) . tshow) (breakpointSkip spec)
    <> maybe "" (" if " <>) (breakpointCondition spec)

-- | The breakpoints that hdb has, at the other end of one connection.
data Breakpoints = Breakpoints
  { breakpointsClient :: Client
  , breakpointsRoot :: FilePath
  -- ^ The real path of the project folder.
  , breakpointsFiles :: IORef [FilePath]
  -- ^ The files where hdb has breakpoints now, by the path that mistnet sent.
  }

-- | The breakpoints of a new connection: hdb has none. Give the real path of
-- the project folder.
newBreakpoints :: Client -> FilePath -> IO Breakpoints
newBreakpoints client root = Breakpoints client root <$> newIORef []

-- | Replace all breakpoints in hdb: remove the ones of the last call, and set
-- the breakpoints of the specs. The result has the state of each spec, in the
-- order of the specs. The failure is a 'ClientFailure' or an
-- 'UnreadableReply'. After a failure, end the run: hdb can have a part of the
-- breakpoints. Call this only when hdb can answer, not while the program
-- runs.
replaceBreakpoints :: Breakpoints -> [BreakpointSpec] -> IO (Either Failure [BreakpointStatus])
replaceBreakpoints breakpoints specs = runExceptT $ do
  old <- liftIO (readIORef (breakpointsFiles breakpoints))
  forM_ old $ \path -> setBreakpoints client path []
  (statuses, files) <- setAll client (breakpointsRoot breakpoints) specs
  liftIO (writeIORef (breakpointsFiles breakpoints) files)
  pure statuses
  where
    client = breakpointsClient breakpoints

-- | Set the breakpoints. For each file: one request for each breakpoint
-- alone, to get its replies, and then one request with all of them, because
-- each request replaces the one before. One breakpoint needs one request. The
-- result has the state of each spec, and the paths of the files where hdb has
-- breakpoints now.
setAll :: Client -> FilePath -> [BreakpointSpec] -> ExceptT Failure IO ([BreakpointStatus], [FilePath])
setAll client root specs = do
  keyed <- liftIO $ forM (zip [0 :: Int ..] specs) $ \(i, spec) -> do
    real <- canonicalizePath (root </> breakpointFile spec)
    pure (real, [(i, spec)])
  let byFile = Map.elems (Map.fromListWith (flip (++)) keyed)
  answers <- forM byFile $ \entries -> do
    let fileSpecs = map snd entries
    paths <- liftIO (nub . concat <$> mapM (breakpointPaths root . breakpointFile) fileSpecs)
    (replies, known) <- firstKnown (\path -> forM fileSpecs (\spec -> send path [spec])) paths
    -- hdb has breakpoints in the file only when it verified one.
    let used
          | any (any breakpointResultVerified) replies = known
          | otherwise = Nothing
    forM_ used $ \path ->
      when (length fileSpecs > 1) (void (send path fileSpecs))
    let
      hint spec
        | isJust known = Nothing
        | otherwise = pathHint root (breakpointFile spec)
      answer spec own = (spec, placeOf own, answerOf (hint spec) spec own)
      status (i, spec) final = (i, BreakpointStatus spec final)
    pure (zipWith status entries (markReplaced (zipWith answer fileSpecs replies)), used)
  pure (map snd (sortOn fst (concatMap fst answers)), mapMaybe snd answers)
  where
    send :: FilePath -> [BreakpointSpec] -> ExceptT Failure IO [BreakpointResult]
    send path some = do
      body <- setBreakpoints client path some
      either (throwE . UnreadableReply "setBreakpoints" . T.pack) pure (fieldOf "breakpoints" body)
    -- hdb compares paths as text (hdb issue #422). So try each form of the
    -- path until hdb knows the file. Without such a form, keep the replies
    -- for the first one.
    firstKnown _ [] = pure ([], Nothing)
    firstKnown try (path : rest) = do
      replies <- try path
      if any knows replies
        then pure (replies, Just path)
        else do
          (later, known) <- firstKnown try rest
          pure (if isJust known then later else replies, known)
    -- For a path that hdb does not know, it sends one reply that is not
    -- verified. So no reply at all also shows that hdb knows the file: it
    -- found the line, but there is only dead code.
    knows own = null own || any breakpointResultVerified own

-- | The answer for a breakpoint, from the replies to a request with only this
-- breakpoint. hdb 0.15.0.0 sends several verified replies for some @where@
-- bindings, all with one place, and none for dead code. The line in a reply is
-- the start of the expression, which can be before the line of the breakpoint.
-- A line without code gets one reply that is not verified. A breakpoint with a
-- skip and a condition gets the same reply for each line: hdb does not support
-- this combination.
answerOf :: Maybe PathHint -> BreakpointSpec -> [BreakpointResult] -> BreakpointAnswer
answerOf _ _ [] = NoAnswer
answerOf hint spec (reply : _)
  | breakpointResultVerified reply = Verified (breakpointResultLine reply)
  | Just message <- breakpointResultMessage reply = NotVerified message
  | isJust (breakpointSkip spec) && isJust (breakpointCondition spec) = SkipWithCondition
  | otherwise = CannotStop hint

-- | A place where hdb can stop: the start and the end of an expression, each
-- as a line and a column. Two expressions can have one start and two ends.
-- They are two places.
type Place = (Int, Int, Int, Int)

-- | The place of a breakpoint that hdb verified. hdb 0.15.0.0 takes one place
-- for each breakpoint, and all its replies have this place.
placeOf :: [BreakpointResult] -> Maybe Place
placeOf (reply : _)
  | breakpointResultVerified reply =
      (,,,)
        <$> breakpointResultLine reply
        <*> breakpointResultColumn reply
        <*> breakpointResultEndLine reply
        <*> breakpointResultEndColumn reply
placeOf _ = Nothing

-- | hdb keeps one breakpoint for each place: the last one in the request with
-- all breakpoints of the file. So change the answer of a breakpoint when a
-- later one has its place. The breakpoints are those of one file, in the
-- order of the request, each with its place and its answer.
markReplaced :: [(BreakpointSpec, Maybe Place, BreakpointAnswer)] -> [BreakpointAnswer]
markReplaced breakpoints = zipWith mark [0 :: Int ..] breakpoints
  where
    -- The breakpoint that hdb keeps at each place: 'Map.fromList' takes the
    -- last one.
    keptAt = Map.fromList [(place, (i, spec)) | (i, (spec, Just place, _)) <- zip [0 ..] breakpoints]
    mark i (_, place, answer) = case place >>= (`Map.lookup` keptAt) of
      Just (kept, later) | kept /= i -> Replaced later
      _ -> answer

-- | Send a @setBreakpoints@ request, and give the body of its reply. The
-- request replaces all breakpoints of the path.
setBreakpoints :: Client -> FilePath -> [BreakpointSpec] -> ExceptT Failure IO Value
setBreakpoints client path specs =
  withExceptT ClientFailure
    $ ExceptT
    $ request client replyTimeout "setBreakpoints"
    $ setBreakpointsArguments path specs

setBreakpointsArguments :: FilePath -> [BreakpointSpec] -> Value
setBreakpointsArguments path specs =
  object
    [ "source" .= object ["name" .= takeFileName path, "path" .= path]
    , "breakpoints" .= map breakpoint specs
    , "sourceModified" .= False
    ]
  where
    breakpoint spec =
      object $
        ["line" .= breakpointLine spec]
          ++ ["condition" .= condition | Just condition <- [breakpointCondition spec]]
          ++ ["hitCondition" .= tshow skip | Just skip <- [breakpointSkip spec]]

-- | Is the file of a breakpoint outside the project folder? The check
-- compares whole folder names, so @/w/project2@ is outside @/w/proj@.
outsideProject :: FilePath -> FilePath -> Bool
outsideProject root file
  | isAbsolute file = isJust (pathThroughProject root file)
  | otherwise = take 1 (splitDirectories (normalise file)) == [".."]

-- | The paths that mistnet tries for the file of a breakpoint, in this
-- order: the path as the user wrote it, the real path (without symbolic
-- links and @..@), and the path through the project folder
-- ('pathThroughProject'). A relative path has one form only.
breakpointPaths :: FilePath -> FilePath -> IO [FilePath]
breakpointPaths root file
  | isAbsolute file = do
      real <- canonicalizePath file
      pure (nub ([file, real] ++ maybeToList (pathThroughProject root real)))
  | otherwise = pure [root </> file]

-- | For an absolute path outside the project folder: the same file as a
-- path through the project folder, for example @PROJECT/../lib/src/Lib.hs@.
-- hdb knows a module by this form when @cabal.project@ names its package as
-- @../lib@.
pathThroughProject :: FilePath -> FilePath -> Maybe FilePath
pathThroughProject root file
  | isAbsolute file && not (null rootRest) =
      Just (root </> joinPath (replicate (length rootRest) ".." ++ fileRest))
  | otherwise = Nothing
  where
    rootParts = splitDirectories (normalise root)
    fileParts = splitDirectories (normalise file)
    common = length (takeWhile id (zipWith (==) rootParts fileParts))
    rootRest = drop common rootParts
    fileRest = drop common fileParts

-- | What to try for a file outside the project folder, when no reply shows
-- that hdb knows it. hdb gives the same answer for a line without code and for
-- a file that it knows by another path (hdb issue #422).
pathHint :: FilePath -> FilePath -> Maybe PathHint
pathHint root file
  | not (outsideProject root file) = Nothing
  | isAbsolute file = Just TryCabalProjectPath
  | otherwise = Just TryAbsolutePath

tshow :: Show a => a -> Text
tshow = T.pack . show
