module Main (main) where

import ConventionTests (conventionTests)
import FramingTests (framingTests)
import HdbErrorTests (hdbErrorTests)
import McpArgumentTests (mcpArgumentTests)
import MessageTests (messageTests)
import OptionsTests (optionsTests)
import PathTests (pathTests)
import RenderTests (renderTests)
import ScriptedTests (scriptedTests)
import Test.Tasty (defaultMain, localOption, mkTimeout, testGroup)

main :: IO ()
main =
  defaultMain
    ( testGroup
        "unit"
        [ conventionTests
        , framingTests
        , hdbErrorTests
        , mcpArgumentTests
        , messageTests
        , optionsTests
        , pathTests
        , renderTests
        , -- A wrong script must fail, not wait for the long timeouts of the core.
          localOption (mkTimeout 15000000) scriptedTests
        ]
    )
