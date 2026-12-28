{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | What the modules of a Lua toolbox offer, to tell a model that calls a
module as if it were a tool (@fs@, @fs.read@, @fs_read@) how to use it.
-}
module System.Agents.Tools.LuaToolbox.Catalog (
    LuaModule (..),
    LuaFunction (..),
    enabledModules,
    hasFileAccess,
    hasHttpAccess,
    hasToolAccess,

    -- * Calls to an unknown tool
    LuaToolModules (..),
    ModuleCall (..),
    moduleCall,
) where

import Data.List (find)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import qualified Data.Text as Text

import System.Agents.Base (
    LuaHttpMode (..),
    LuaToolboxDescription (..),
    defaultFileSandboxConfig,
    effectiveFileSandbox,
    fsbPredicate,
    luaToolboxEffectiveHttpMode,
 )
import System.Agents.FileSandbox.Predicate (PathPredicate (AlwaysDeny))

-- | A module, its main function first.
data LuaModule = LuaModule
    { moduleName :: Text
    , moduleFunctions :: [LuaFunction]
    }
    deriving (Show, Eq)

data LuaFunction = LuaFunction
    { functionName :: Text
    , functionExample :: Text
    -- ^ A whole script that calls it
    }
    deriving (Show, Eq)

{- | The modules that can do something with this configuration. The others
exist in a script too, but refuse every call.
-}
enabledModules :: LuaToolboxDescription -> [LuaModule]
enabledModules config =
    concat
        [
            [ luaModule "json" [("encode", "{a = 1}"), ("decode", "'{\"a\": 1}'")]
            , luaModule
                "text"
                [ ("split", "'a,b', ','")
                , ("find", "'some text', 'text'")
                , ("gsub", "'some text', 'old', 'new'")
                , ("startswith", "'some text', 'some'")
                , ("endswith", "'some text', 'text'")
                , ("sub", "'some text', 1, 4")
                , ("len", "'some text'")
                , ("lower", "'some text'")
                , ("upper", "'some text'")
                , ("trim", "' some text '")
                ]
            , luaModule
                "time"
                [ ("now", "")
                , ("format", "time.now(), '%Y-%m-%d'")
                , ("diff", "time.now(), 0")
                , ("sleep", "1")
                ]
            ]
        , [ luaModule
                "fs"
                [ ("read", "'path'")
                , ("search", "'path', 'text'")
                , ("write", "'path', 'content'")
                , ("patch", "'path', 'old text', 'new text'")
                , ("list", "'directory'")
                , ("exists", "'path'")
                , ("isdir", "'path'")
                , ("isfile", "'path'")
                , ("mkdir", "'directory'")
                ]
          | hasFileAccess config
          ]
        , [ luaModule
                "http"
                [ ("get", "'url'")
                , ("post", "'url', 'body'")
                , ("request", "{method = 'PUT', url = 'url', body = 'body'}")
                ]
          | hasHttpAccess config
          ]
        , [ luaModule "tools" [("call", "'" <> tool <> "', {--[[ the arguments of that tool ]]}"), ("list", "")]
          | tool : _ <- [config.luaToolboxAllowedTools]
          ]
        ]
  where
    luaModule name functions =
        LuaModule name [LuaFunction f ("return " <> name <> "." <> f <> "(" <> args <> ")") | (f, args) <- functions]

-- | Whether the toolbox's file sandbox lets the @fs@ module reach anything.
hasFileAccess :: LuaToolboxDescription -> Bool
hasFileAccess config =
    fsbPredicate (effectiveFileSandbox defaultFileSandboxConfig config.luaToolboxFileSandbox) /= AlwaysDeny

-- | Whether the @http@ module can reach any host.
hasHttpAccess :: LuaToolboxDescription -> Bool
hasHttpAccess config = case luaToolboxEffectiveHttpMode config of
    LuaHttpDenylist -> True
    LuaHttpAllowlist -> not (null config.luaToolboxAllowedHosts)

-- | Whether the @tools@ module can call any tool.
hasToolAccess :: LuaToolboxDescription -> Bool
hasToolAccess config = not (null config.luaToolboxAllowedTools)

-------------------------------------------------------------------------------

-- | A Lua tool an agent has: its name for the model, and its enabled modules.
data LuaToolModules = LuaToolModules
    { luaToolName :: Text
    , luaToolModules :: [LuaModule]
    }
    deriving (Show, Eq)

-- | What a call to an unknown tool named, when that is a module of a Lua tool.
data ModuleCall
    = -- | A module, or one of its functions: the example shows it
      KnownCall LuaToolModules LuaModule LuaFunction
    | -- | A module, followed by something that is not one of its functions
      UnknownFunction LuaToolModules LuaModule

{- | Reads the name of an unknown tool as a module (@fs@), alone or followed by
@.@ or @_@ and a function (@fs.read@, @fs_read@), ignoring case. The first
Lua tool that has the module enabled is the one to use.
-}
moduleCall :: [LuaToolModules] -> Text -> Maybe ModuleCall
moduleCall luaTools called =
    listToMaybe
        [ outcome
        | tool <- luaTools
        , m <- tool.luaToolModules
        , m.moduleName == name
        , outcome <- outcomes tool m
        ]
  where
    (name, rest) = Text.break (`elem` ['.', '_']) (Text.toLower called)
    outcomes tool m
        | Text.null rest = [KnownCall tool m f | f <- take 1 m.moduleFunctions]
        | Just f <- find ((== Text.drop 1 rest) . functionName) m.moduleFunctions = [KnownCall tool m f]
        | otherwise = [UnknownFunction tool m]
