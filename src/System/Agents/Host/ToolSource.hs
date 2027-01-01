{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Where a registered tool comes from, as the tool lists and the agents' descriptions say it.
module System.Agents.Host.ToolSource (toolSource) where

import Data.List (sortOn)
import Data.Ord (Down (..))
import Data.Text (Text)
import qualified Data.Text as Text
import System.FilePath (takeFileName)

import System.Agents.Tools.Base (ToolDef (..))
import qualified System.Agents.Tools.IO as IOTools
import System.Agents.Tools.ScriptTypes (ScriptDescription (..))

{- | Where a tool comes from: a kind and, when there is one, the toolbox,
server, script or helper. Tools built as IO scripts (OpenAPI and PostgREST
operations, helpers, the helper-management tools) are told apart by the
prefix of their name, which their toolbox sets.
-}
toolSource :: [Text] -> Text -> ToolDef -> (Text, Maybe Text)
toolSource servers name = \case
    BashTool script -> ("bash", Just (Text.pack (takeFileName script.scriptPath)))
    MCPTool _ ->
        -- The longest server name that prefixes the tool's: "a_b" wins over "a".
        case sortOn (Down . Text.length) [s | s <- servers, ("mcp_" <> s <> "_") `Text.isPrefixOf` name] of
            (s : _) -> ("mcp", Just s)
            [] -> ("mcp", Nothing)
    IOTool io
        | Just slug <- Text.stripPrefix "prompt_agent_" io.ioSlug -> ("helper", Just slug)
        | "openapi_" `Text.isPrefixOf` io.ioSlug -> ("openapi", Nothing)
        | "postgrest_" `Text.isPrefixOf` io.ioSlug -> ("postgrest", Nothing)
        | otherwise -> ("builtin", Just io.ioSlug)
    OpenAPITool box _ -> ("openapi", Just box)
    PostgRESTool box _ -> ("postgrest", Just box)
    SqliteTool _ -> ("builtin", Just "sqlite")
    SystemTool _ -> ("builtin", Just "system")
    DeveloperTool _ -> ("builtin", Just "developer")
    LuaTool box _ -> ("lua", Just box)
    MetaTool op -> ("meta", Just op)
    SkillScriptTool _ -> ("skill", Nothing)
    DeclaredTool box
        | box == "session" -> ("session", Nothing)
        | otherwise -> ("declared", Just box)
