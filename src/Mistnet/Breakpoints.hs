{-# LANGUAGE OverloadedStrings #-}

-- | The breakpoints of a run: their syntax, the paths of their files, and
-- the requests that set them in hdb. The rules are in one place:
--
-- * The syntax is @FILE:LINE [skip N] [if CONDITION]@. 'parseBreakpointSpec'
--   and 'renderBreakpointSpec' read and write it.
-- * A @setBreakpoints@ request replaces all breakpoints of its source. So
--   the breakpoints go in one request for each file, grouped by the real
--   path of the file. The text of the path can differ: @app/Main.hs@ and its
--   absolute path name the same file.
-- * hdb compares paths as text (hdb issue #422). So mistnet tries each form
--   of the path of a file until hdb verifies a breakpoint ('breakpointPaths').
--   When hdb verifies none, a breakpoint in a file outside the project folder
--   gets a 'PathHint'.
-- * hdb answers a @setBreakpoints@ request with one list of replies, with no
--   link from a reply to its breakpoint. So mistnet asks
--   @breakpointLocations@ for the line of each breakpoint, and cuts the list
--   into one group for each breakpoint ('pairReplies'). When the replies do
--   not fit, the answer is 'Unmatched'.
-- * The files where hdb has breakpoints are a value ('BreakpointFiles'). A
--   later call removes the breakpoints of these files.
module Mistnet.Breakpoints
  ( -- * Syntax
    parseBreakpointSpec
  , renderBreakpointSpec

    -- * Setting
  , BreakpointFiles
  , noBreakpointFiles
  , replaceBreakpoints
  , pairReplies
  , withPathHints

    -- * Paths
  , outsideProject
  , breakpointPaths
  , pathThroughProject
  ) where

import Control.Monad (forM, forM_)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT, throwE, withExceptT)
import Data.Aeson (Value, object, (.=))
import Data.Char (isDigit, isSpace)
import Data.List (nub, sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe, maybeToList)
import Data.Text (Text)
import Data.Text qualified as T
import Mistnet.Dap.Client (Client, replyTimeout, request)
import Mistnet.Dap.Message (BreakpointLocation (..), BreakpointResult (..), fieldOf)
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
          <> ". Use FILE:LINE [skip N] [if CONDITION], for example src/Main.hs:12 skip 2 if n > 3"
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

-- | The files where hdb has breakpoints, by the path that mistnet sent.
newtype BreakpointFiles = BreakpointFiles [FilePath]

-- | No breakpoints in hdb: the state at the start of a run.
noBreakpointFiles :: BreakpointFiles
noBreakpointFiles = BreakpointFiles []

-- | Replace all breakpoints in hdb: remove the breakpoints of the files in
-- 'BreakpointFiles', and set the breakpoints of the specs. The result has
-- the state of each spec, in the order of the specs, and the files where
-- hdb has breakpoints now. The first function says how a failed request
-- ends the run. Call this only when hdb can answer, not while the program
-- runs.
replaceBreakpoints ::
  (ClientError -> End) ->
  Client ->
  -- | The real path of the project folder.
  FilePath ->
  BreakpointFiles ->
  [BreakpointSpec] ->
  IO (Either End ([BreakpointStatus], BreakpointFiles))
replaceBreakpoints toEnd client root (BreakpointFiles old) specs = runExceptT $ do
  forM_ old $ \path ->
    withExceptT toEnd (ExceptT (request client replyTimeout "setBreakpoints" (setBreakpointsArguments path [])))
  (statuses, files) <- setAll toEnd client root specs
  pure (withPathHints root statuses, BreakpointFiles files)

-- | Set the breakpoints, one request for each file. The result has the
-- state of each spec, and the paths of the files where hdb has breakpoints
-- now.
setAll ::
  (ClientError -> End) -> Client -> FilePath -> [BreakpointSpec] -> ExceptT End IO ([BreakpointStatus], [FilePath])
setAll toEnd client root specs = do
  keyed <- liftIO $ forM (zip [0 :: Int ..] specs) $ \(i, spec) -> do
    real <- canonicalizePath (root </> breakpointFile spec)
    pure (real, [(i, spec)])
  let byFile = Map.elems (Map.fromListWith (flip (++)) keyed)
  answers <- forM byFile $ \entries -> do
    let fileSpecs = map snd entries
        send path = do
          body <-
            withExceptT toEnd
              $ ExceptT
              $ request client replyTimeout "setBreakpoints"
              $ setBreakpointsArguments path fileSpecs
          either
            (throwE . EndFailed . UnreadableReply "setBreakpoints" . T.pack)
            pure
            (fieldOf "breakpoints" body)
    paths <- liftIO (nub . concat <$> mapM (breakpointPaths root . breakpointFile . snd) entries)
    (chosen, used) <- firstVerified send Nothing paths
    states <- case chosen of
      Nothing -> pure (map (const NoAnswer) fileSpecs)
      Just (path, replies) -> do
        located <- locate toEnd client path fileSpecs
        pure (matchReplies fileSpecs located replies)
    pure (zipWith (\(i, spec) state -> (i, BreakpointStatus spec state)) entries states, used)
  pure (map snd (sortOn fst (concatMap fst answers)), mapMaybe snd answers)
  where
    -- hdb compares paths as text (hdb issue #422). So try each form of the
    -- path until hdb verifies a breakpoint. Without one, keep the first
    -- answer. The result also has the path of the kept answer, and the path
    -- that hdb verified, if there is one.
    firstVerified _ kept [] = pure (kept, Nothing)
    firstVerified send kept (path : rest) = do
      replies <- send path
      if any breakpointResultVerified replies
        then pure (Just (path, replies), Just path)
        else firstVerified send (Just (fromMaybe (path, replies) kept)) rest

-- | Where hdb can stop for the line of each spec: the line of the code, or
-- 'Nothing' for a line without code. The answer is 'Nothing' for the whole
-- list when hdb refuses a @breakpointLocations@ request: then mistnet
-- cannot match the replies of @setBreakpoints@ ('matchReplies'). A request
-- that gets no reply, or a closed connection, ends the run, as for any
-- other request.
-- Use the path that the replies are from, because hdb compares paths as
-- text.
locate ::
  (ClientError -> End) -> Client -> FilePath -> [BreakpointSpec] -> ExceptT End IO (Maybe [Maybe Int])
locate toEnd client path specs = sequence <$> mapM one specs
  where
    one spec = do
      reply <- liftIO (request client replyTimeout "breakpointLocations" (locationsArguments path spec))
      case reply of
        Right body -> pure (either (const Nothing) (Just . fmap locationLine . listToMaybe) (fieldOf "breakpoints" body))
        Left (Failed _ _) -> pure Nothing
        Left err -> throwE (toEnd err)

-- | The answer for each spec. When the replies do not fit the locations, or
-- there are no locations, the answer for each spec is 'Unmatched'.
matchReplies :: [BreakpointSpec] -> Maybe [Maybe Int] -> [BreakpointResult] -> [BreakpointAnswer]
matchReplies specs located replies =
  fromMaybe (map (const Unmatched) specs) (located >>= \lines' -> pairReplies (zip specs lines') replies)

-- | Cut the replies of hdb to one @setBreakpoints@ request into one group
-- for each breakpoint, and give the answer of each group. The breakpoints
-- come with the line where hdb can stop for them ('locate'). hdb sends the
-- replies of all breakpoints in one list, in the order of the breakpoints,
-- and the number of replies for one breakpoint is not fixed:
--
-- * A line without code gets one reply, not verified, with no line.
-- * A line with code gets one verified reply for each place where hdb can
--   stop (a @where@ binding can have several), all with the line. A line
--   with dead code gets none.
-- * hdb 0.15.0.0 ignores a breakpoint with a hit count and a condition. It
--   gets one reply, not verified, with no line, although its line has code.
--
-- A breakpoint can have no reply of its own: its line has dead code, or the
-- replies of an earlier breakpoint at the same line are next to its
-- replies. Then it gets the answer of an earlier breakpoint at its line, or
-- 'NoAnswer' when there is none. 'Nothing' means that the replies do not
-- fit: one is left over, a reply for a line without code is missing, or one
-- has another line.
pairReplies :: [(BreakpointSpec, Maybe Int)] -> [BreakpointResult] -> Maybe [BreakpointAnswer]
pairReplies = go Map.empty
  where
    -- The answers so far, by line.
    go _ [] [] = Just []
    go _ [] _ = Nothing
    go seen ((spec, resolved) : rest) replies = case resolved of
      Nothing -> single
      Just line
        | ignoredByHdb spec
        , Just _ <- takeUnverified replies ->
            single
        | otherwise ->
            let (run, more) = span (verifiedAt line) replies
                answer = case run of
                  first : _ -> answerOf first
                  [] -> Map.findWithDefault NoAnswer line seen
             in (answer :) <$> go (Map.insert line answer seen) rest more
      where
        single = do
          (answer, more) <- takeUnverified replies
          (answer :) <$> go seen rest more
    ignoredByHdb spec = isJust (breakpointSkip spec) && isJust (breakpointCondition spec)
    verifiedAt line reply = breakpointResultVerified reply && breakpointResultLine reply == Just line
    takeUnverified (reply : more)
      | not (breakpointResultVerified reply)
      , Nothing <- breakpointResultLine reply =
          Just (answerOf reply, more)
    takeUnverified _ = Nothing

answerOf :: BreakpointResult -> BreakpointAnswer
answerOf (BreakpointResult True line _) = Verified line
answerOf (BreakpointResult False _ (Just message)) = NotVerified message
answerOf (BreakpointResult False _ Nothing) = CannotStop Nothing

-- | Add the hint to each breakpoint that hdb did not verify, and gave no
-- message for, in a file outside the project folder. hdb gives the same
-- answer for a line without code and for a file that it knows by another
-- path (hdb issue #422). If hdb verified another breakpoint in the same
-- file, it knows the file, so the line has no code, and there is no hint.
withPathHints :: FilePath -> [BreakpointStatus] -> [BreakpointStatus]
withPathHints root statuses = map hint statuses
  where
    hint status = case statusAnswer status of
      CannotStop Nothing
        | outsideProject root file && not (fileIsKnown file) ->
            status {statusAnswer = CannotStop (Just (form file))}
        where
          file = breakpointFile (statusSpec status)
      _ -> status
    fileIsKnown file = any (\other -> statusVerified other && breakpointFile (statusSpec other) == file) statuses
    form file
      | isAbsolute file = TryCabalProjectPath
      | otherwise = TryAbsolutePath

-- | The arguments of a @breakpointLocations@ request for the line of a spec.
locationsArguments :: FilePath -> BreakpointSpec -> Value
locationsArguments path spec = object ["source" .= sourceOf path, "line" .= breakpointLine spec]

sourceOf :: FilePath -> Value
sourceOf path = object ["name" .= takeFileName path, "path" .= path]

setBreakpointsArguments :: FilePath -> [BreakpointSpec] -> Value
setBreakpointsArguments path specs =
  object
    [ "source" .= sourceOf path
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

tshow :: Show a => a -> Text
tshow = T.pack . show
