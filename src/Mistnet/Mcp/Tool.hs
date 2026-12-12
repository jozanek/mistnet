-- | The tool of the MCP server, and its descriptions.
--
-- They are in their own module, because a Template Haskell splice cannot
-- use names from its own module.
module Mistnet.Mcp.Tool
  ( Tool (..)
  , ExceptionChoice (..)
  , toolDescriptions
  ) where

import Data.Text (Text)

-- | Where to stop on exceptions. In JSON: @none@, @uncaught@ or @all@.
data ExceptionChoice = None | Uncaught | All
  deriving (Eq, Show)

-- | The one tool, @snapshot@. Its fields are the options of the CLI command
-- @mistnet snapshot@ that an agent uses.
data Tool = Snapshot
  { project :: Maybe Text
  , entry :: Maybe Text
  , args :: Maybe [Text]
  , breakpoints :: Maybe [Text]
  , exceptions :: Maybe ExceptionChoice
  , expressions :: Maybe [Text]
  , stops :: Maybe Int
  , timeout :: Maybe Int
  }
  deriving (Eq, Show)

-- | The tool description has the same facts as the skill file of the CLI
-- (skills/mistnet/SKILL.md), so that an agent gets the same help through
-- both interfaces.
toolDescriptions :: [(String, String)]
toolDescriptions =
  [ ("Snapshot", snapshotDescription)
  , ("project", "The project folder. The default is the folder where the MCP server runs.")
  , ("entry", "The file with main, relative to the project folder. The default is app/Main.hs, else Main.hs.")
  , ("args", "Arguments for the program.")
  , ("breakpoints", "Breakpoints, each in the form FILE:LINE [skip N] [if CONDITION].")
  , ("exceptions", "Stop at exceptions: none (the default), uncaught, or all.")
  , ("expressions", "Haskell expressions to evaluate at each stop.")
  , ("stops", "Stop at most this many times. The default is 1.")
  , ("timeout", "Wait at most this many seconds for each stop. The default is 60.")
  ]

snapshotDescription :: String
snapshotDescription =
  unwords
    [ "Debug a Haskell program with hdb, the debugger for GHC."
    , "One call runs the program once: it stops at the breakpoints or at exceptions,"
    , "and returns the stack, the local variables and the values of your expressions at each stop."
    , "Then the session ends."
    , "\n\nA breakpoint has the form FILE:LINE [skip N] [if CONDITION], for example"
    , "\"src/Main.hs:12\" or \"src/Main.hs:12 skip 2 if n > 3\"."
    , "FILE is relative to the project folder, or an absolute path. \"skip N\" skips the first N hits."
    , "CONDITION is a Haskell expression: the program stops only when it is True."
    , "Breakpoints work only in modules of the project."
    , "To stop inside a library, the source of the library must be a package of the project."
    , "For a package outside the project folder, use the absolute path of the file,"
    , "or the path with .. as cabal.project writes it, for example ../lib/src/Lib.hs:5."
    , "\n\nexceptions: \"uncaught\" stops where the program throws an uncaught exception;"
    , "\"all\" stops at every exception."
    , "\n\nexpressions: Haskell expressions, evaluated at each stop in its scope."
    , "An evaluation forces lazy values. If it throws an exception, the result shows the exception."
    , "\n\nAt a breakpoint, only the variables that the code at that line uses are in scope."
    , "In the result, _ is a value that the program has not evaluated yet:"
    , "ask for it as an expression to see it."
    , "A value with a constructor shows only its outer constructor: Just 2 shows as Just."
    , "To see the whole value, ask for show EXPR, for example \"show total\"."
    , "The type needs a Show instance."
    , "show EXPR fails when the type of the value is a type variable, for example x :: a,"
    , "and the program has not evaluated the value yet."
    , "Break in a caller where the type is known, or ask for an expression with a known type,"
    , "for example length xs."
    , "\n\nstops: between two stops, the program continues."
    , "The result also shows the program output so far, and how the session ended,"
    , "for example with a compile error, or with no stop within the timeout."
    , "\n\nLimits: each call runs the program from the start, and loads the whole project again."
    , "A small project takes 2 to 4 seconds. A large one takes longer, and the first load can take more than a minute."
    , "A project cannot load when a test suite or benchmark has build-tool-depends"
    , "on an executable of the same project."
    , "The program cannot read stdin."
    ]
