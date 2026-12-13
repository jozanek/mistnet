module Main (main) where

import FramingTests (framingTests)
import HdbErrorTests (hdbErrorTests)
import McpArgumentTests (mcpArgumentTests)
import MessageTests (messageTests)
import OptionsTests (optionsTests)
import PathTests (pathTests)
import RenderTests (renderTests)
import Test.Tasty (defaultMain, testGroup)

main :: IO ()
main = defaultMain (testGroup "unit" [framingTests, hdbErrorTests, mcpArgumentTests, messageTests, optionsTests, pathTests, renderTests])
