module Main (main) where

import BreakpointTests (breakpointTests)
import ConventionTests (conventionTests)
import FramingTests (framingTests)
import HdbErrorTests (hdbErrorTests)
import McpArgumentTests (mcpArgumentTests)
import MessageTests (messageTests)
import OptionsTests (optionsTests)
import RenderTests (renderTests)
import ScriptedTests (scriptedTests)
import Test.Tasty (defaultMain, localOption, mkTimeout, testGroup)

main :: IO ()
main =
  defaultMain
    ( testGroup
        "unit"
        [ breakpointTests
        , conventionTests
        , framingTests
        , hdbErrorTests
        , mcpArgumentTests
        , messageTests
        , optionsTests
        , renderTests
        , -- A wrong script must fail, not wait for the long timeouts of the core.
          localOption (mkTimeout 15000000) scriptedTests
        ]
    )
