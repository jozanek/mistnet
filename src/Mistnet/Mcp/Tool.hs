{-# LANGUAGE DuplicateRecordFields #-}

-- | The tools of the MCP server, and their descriptions.
--
-- They are in their own module, because a Template Haskell splice cannot
-- use names from its own module.
module Mistnet.Mcp.Tool
  ( Tool (..)
  , RunInput (..)
  , ExceptionChoice (..)
  , StepChoice (..)
  , toolDescriptions
  ) where

import Data.Text (Text)

-- | Where to stop on exceptions. In JSON: @none@, @uncaught@ or @all@.
data ExceptionChoice = None | Uncaught | All
  deriving (Eq, Show)

-- | How the program goes on from a stop. In JSON: @continue@, @next@ or
-- @step_in@.
data StepChoice = Continue | Next | StepIn
  deriving (Eq, Show)

-- | The input that starts a run: the fields of @session_start@. The library
-- makes a flat input schema from the record. @snapshot@ also has @stops@.
-- With @stops@ next to the record, the schema would be nested, so 'Snapshot'
-- lists the fields again. The fields are strict, so that a 'RunInput' without
-- one of them does not compile.
data RunInput = RunInput
  { project :: !(Maybe Text)
  , entry :: !(Maybe Text)
  , args :: !(Maybe [Text])
  , breakpoints :: !(Maybe [Text])
  , exceptions :: !(Maybe ExceptionChoice)
  , expressions :: !(Maybe [Text])
  , timeout :: !(Maybe Int)
  }
  deriving (Eq, Show)

-- | The tools. Each constructor is a tool. The fields of @snapshot@ are the
-- options of the CLI command @mistnet snapshot@ that an agent uses. The
-- session tools exist only in the MCP server.
data Tool
  = Snapshot
      { project :: Maybe Text
      , entry :: Maybe Text
      , args :: Maybe [Text]
      , breakpoints :: Maybe [Text]
      , exceptions :: Maybe ExceptionChoice
      , expressions :: Maybe [Text]
      , stops :: Maybe Int
      , timeout :: Maybe Int
      }
  | SessionStart RunInput
  | SessionStep {action :: StepChoice}
  | SessionEvaluate {expressions :: Maybe [Text]}
  | SessionBreakpoints
      { breakpoints :: Maybe [Text]
      , expressions :: Maybe [Text]
      }
  | SessionEnd
  deriving (Eq, Show)

-- | The description of the snapshot tool has the same facts as the skill
-- file of the CLI (skills/mistnet/SKILL.md), so that an agent gets the same
-- help through both interfaces. Only the advice to use a session for more
-- than one look is not in the skill file, because the CLI has no session.
-- A field has one description in all tools.
toolDescriptions :: [(String, String)]
toolDescriptions =
  [ ("Snapshot", snapshotDescription)
  , ("SessionStart", sessionStartDescription)
  , ("SessionStep", sessionStepDescription)
  , ("SessionEvaluate", sessionEvaluateDescription)
  , ("SessionBreakpoints", sessionBreakpointsDescription)
  , ("SessionEnd", sessionEndDescription)
  , ("project", "The project folder. The default is the folder where the MCP server runs.")
  , ("entry", "The file with main, relative to the project folder. The default is app/Main.hs, else Main.hs.")
  , ("args", "Arguments for the program.")
  , ("breakpoints", "Breakpoints, each in the form FILE:LINE [skip N] [if CONDITION].")
  , ("exceptions", "Stop at exceptions: none (the default), uncaught, or all.")
  , ("expressions", "Haskell expressions to evaluate.")
  , ("stops", "Stop at most this many times. The default is 1.")
  , ("timeout", "Wait at most this many seconds for each stop. The default is 60.")
  , ("action", "How the program goes on: continue, next or step_in.")
  ]

sessionStartDescription :: String
sessionStartDescription =
  unwords
    [ "Start a debug session with hdb, the debugger for GHC."
    , "Use it instead of snapshot when you expect more than one look at the program."
    , "A session loads the project once. The program stays stopped between calls,"
    , "so each later call takes less than a second, not a new load of the project."
    , "This call loads the project, sets the breakpoints, runs the program to its first stop,"
    , "and returns the stop as the snapshot tool does."
    , "If you give breakpoints, hdb verifies none of them, and exceptions is none, mistnet does not start the program."
    , "The session stays open."
    , "Change the breakpoints with session_breakpoints, and start the program with session_step."
    , "The fields mean the same as in the snapshot tool."
    , "mistnet evaluates the expressions at each stop. session_breakpoints can replace them."
    , "Then use session_step, session_evaluate, session_breakpoints and session_end."
    , "\n\nTo find the right condition for a breakpoint: start without a condition,"
    , "look at the values and test the condition with session_evaluate, replace the breakpoint with one that has the condition"
    , "(session_breakpoints), and continue with session_step."
    , "\n\nThere is one session at a time: a new session_start ends the open session."
    , "A session ends after 10 minutes without a call, and when the program or hdb ends it."
    , "The program runs only once in a session: to see an earlier place again, start a new session."
    ]

sessionStepDescription :: String
sessionStepDescription =
  unwords
    [ "Let the stopped program of the session go on,"
    , "and return the next stop, or the end of the program."
    , "\n\naction: \"continue\" runs to the next breakpoint, or to the end."
    , "\"next\" goes to the next line of the same function: it does not stop inside a function that the line calls."
    , "\"step_in\" goes to the next place where hdb can stop,"
    , "also inside an expression or inside a function that the line calls."
    , "To get out of a function, set a breakpoint in its caller with session_breakpoints, and continue."
    , "\n\nIf mistnet has not started the program yet, session_step starts it, with any action."
    , "It runs the program to the first breakpoint or to the end."
    , "If the program does not stop or finish within the timeout of the session, it still runs."
    , "Then session_step waits again, with any action."
    ]

sessionEvaluateDescription :: String
sessionEvaluateDescription =
  unwords
    [ "Evaluate Haskell expressions at the current stop of the session, in its scope."
    , "Only the variables that the code at the stop uses are in scope."
    , "An evaluation forces lazy values. If it throws an exception, the result shows the exception."
    , "But if a String throws in the middle, for example show xs for a list with an element that throws,"
    , "hdb ends the debug session. Then start a new session, and evaluate a smaller part of the value."
    , "A value with a constructor shows only its outer constructor: to see the whole value,"
    , "ask for show EXPR, for example \"show total\"."
    , "mistnet cuts a value after 2,000 characters, and shows how to ask for a part."
    , "Locals can show a wrong type for a type variable or a newtype."
    , "Then show EXPR gives a wrong value with no error."
    , "Compare Locals with the signature, or with the call when the signature has a type variable."
    , "When they differ, break at the call where the type is known, and evaluate the argument there."
    , "Or give that type, for example show (Unsafe.Coerce.unsafeCoerce x :: Maybe String)."
    , "A wrong type with unsafeCoerce can crash the program."
    , "For a newtype parameter, not a type variable, you can also add {-# NOINLINE f #-} below the function."
    , "Then start a new session, and remove the pragma afterwards."
    ]

sessionBreakpointsDescription :: String
sessionBreakpointsDescription =
  unwords
    [ "Replace all breakpoints of the session,"
    , "and return the state of each new breakpoint."
    , "Each breakpoint has the form FILE:LINE [skip N] [if CONDITION], as in the snapshot tool."
    , "Leave out breakpoints to remove all of them."
    , "When you give expressions, it replaces the expressions that mistnet evaluates at each later stop."
    , "An empty list removes them."
    , "Without expressions, the current expressions stay."
    , "To change only the expressions, send the current breakpoints again:"
    , "a call without breakpoints removes all of them."
    , "This works at a stop and before the program starts: hdb cannot change breakpoints while the program runs."
    ]

sessionEndDescription :: String
sessionEndDescription =
  unwords
    [ "End the debug session: stop the program and hdb."
    , "Returns the program output since the last call."
    ]

snapshotDescription :: String
snapshotDescription =
  unwords
    [ "Debug a Haskell program with hdb, the debugger for GHC."
    , "One call runs the program once: it stops at the breakpoints or at exceptions,"
    , "and returns the stack, the local variables and the values of your expressions at each stop."
    , "Then the session ends."
    , "\n\nUse snapshot for one look. Each call loads the whole project again."
    , "When you expect more than one look, use session_start instead:"
    , "for example, to try another breakpoint or condition, to evaluate more expressions at the same stop,"
    , "or to step through the code."
    , "\n\nA breakpoint has the form FILE:LINE [skip N] [if CONDITION], for example"
    , "\"src/Main.hs:12\", \"src/Main.hs:12 skip 2\" or \"src/Main.hs:12 if n > 3\"."
    , "FILE is relative to the project folder, or an absolute path. \"skip N\" skips the first N hits."
    , "CONDITION is a Haskell expression: the program stops only when it is True."
    , "Use skip or if, not both: hdb does not support them together."
    , "Breakpoints work only in modules of the project."
    , "To stop inside a library, the source of the library must be a package of the project."
    , "For a package outside the project folder, use the absolute path of the file,"
    , "or the path with .. as cabal.project writes it, for example ../lib/src/Lib.hs:5."
    , "\n\nexceptions: \"uncaught\" stops where the program throws an uncaught exception;"
    , "\"all\" stops at every exception."
    , "\n\nexpressions: Haskell expressions, evaluated at each stop in its scope."
    , "An evaluation forces lazy values. If it throws an exception, the result shows the exception."
    , "But if a String throws in the middle, for example show xs for a list with an element that throws,"
    , "hdb ends the debug session. Then evaluate a smaller part of the value."
    , "\n\nAt a breakpoint, only the variables that the code at that line uses are in scope."
    , "In the result, _ is a value that the program has not evaluated yet:"
    , "ask for it as an expression to see it."
    , "A value with a constructor shows only its outer constructor: Just 2 shows as Just."
    , "To see the whole value, ask for show EXPR, for example \"show total\"."
    , "The type needs a Show instance."
    , "mistnet cuts a value after 2,000 characters, and shows how to ask for a part."
    , "An expression fails with \"Cannot resolve unknown runtime type\" when it needs an unknown type variable."
    , "A type variable stays unknown when the program has not evaluated the value yet."
    , "It also stays unknown when the value does not show its type."
    , "Examples are an empty list, and ids :: t Id with newtype Id."
    , "Expressions that do not need the type variable still work, for example length xs for xs :: [a]."
    , "Break at the call where the type is known, and evaluate the argument there."
    , "Or give the type: show (Unsafe.Coerce.unsafeCoerce ids :: Set.Set Id)."
    , "Locals can show a wrong type for a type variable or a newtype."
    , "Then show EXPR gives a wrong value with no error."
    , "Compare Locals with the signature, or with the call when the signature has a type variable."
    , "When they differ, break at the call, or use unsafeCoerce with that type."
    , "A wrong type with unsafeCoerce can crash the program."
    , "For a newtype parameter, not a type variable, you can also add {-# NOINLINE f #-} below the function."
    , "Then run again, and remove the pragma afterwards."
    , "\n\nstops: between two stops, the program continues."
    , "The result also shows the program output so far, and how the session ended,"
    , "for example with a compile error, or with no stop within the timeout."
    , "\n\nLimits: each call runs the program from the start, and loads the whole project again."
    , "A small project takes 2 to 4 seconds. A large one takes longer, and the first load can take more than a minute."
    , "A project cannot load when a test suite or benchmark has build-tool-depends"
    , "on an executable of the same project."
    , "The program cannot read stdin."
    ]
