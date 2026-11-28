{-# LANGUAGE OverloadedStrings #-}

-- | The "Tool not found" message names the closest registered tool.
module ToolNotFoundTests (toolNotFoundTestSuite) where

import Data.Text (Text)
import Test.Tasty
import Test.Tasty.HUnit

import System.Agents.Tools.Base (closestToolName, editDistance, toolNotFoundMessage)

registered :: [Text]
registered = ["bash_ls", "developer_fs", "developer", "sqlite_query"]

toolNotFoundTestSuite :: TestTree
toolNotFoundTestSuite =
    testGroup
        "Tool not found"
        [ testCase "editDistance" $ do
            editDistance "kitten" "sitting" @?= 3
            editDistance "" "abc" @?= 3
            editDistance "same" "same" @?= 0
        , testCase "a typo names the closest tool" $
            closestToolName "sqlite_qeury" registered @?= Just "sqlite_query"
        , testCase "case is ignored" $
            closestToolName "Bash_LS" registered @?= Just "bash_ls"
        , testCase "an old developer_X_developer_tools name maps to developer_X" $
            closestToolName "developer_fs_developer_tools" registered @?= Just "developer_fs"
        , testCase "an old developer_developer_developer_tools name maps to developer" $
            closestToolName "developer_developer_developer_tools" registered @?= Just "developer"
        , testCase "nothing close gives no suggestion" $
            closestToolName "weather" registered @?= Nothing
        , testCase "message with a suggestion" $
            toolNotFoundMessage "bash_sl" registered
                @?= "Tool not found: bash_sl. Did you mean bash_ls?"
        , testCase "message lists the registered tools when nothing is close" $
            toolNotFoundMessage "weather" registered
                @?= "Tool not found: weather. Registered tools: bash_ls, developer_fs, developer, sqlite_query."
        , testCase "message with no registered tools" $
            toolNotFoundMessage "weather" [] @?= "Tool not found: weather. No tools are registered."
        ]
