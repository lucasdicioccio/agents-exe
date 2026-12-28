{-# LANGUAGE OverloadedStrings #-}

{- | The arguments each capability of the developer toolbox takes
("System.Agents.Tools.Arguments").
-}
module System.Agents.Tools.DeveloperToolbox.Arguments (
    checkDeveloperArguments,
) where

import Control.Monad (when)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.ByteString.Lazy as LByteString

import System.Agents.Base (DeveloperToolCapability (..))
import System.Agents.Tools.Arguments
import System.Agents.Tools.DeveloperToolbox.Capabilities (capabilityFromName, capabilityToName, disabledCapability)
import System.Agents.Tools.DeveloperToolbox.Types (DeveloperToolError (..), Toolbox (..))
import System.Agents.Tools.DirectoryListing (listingArguments)

{- | The capability a call asks for and its arguments, when these are right.

A known capability that this toolbox does not enable is refused before its
arguments are looked at, so the model learns at once that it can't call it
(rather than first being told an argument is missing, then on its retry that
the capability is off).
-}
checkDeveloperArguments ::
    Toolbox ->
    -- | The names of all the arguments the tool declares
    [Text] ->
    Aeson.Value ->
    Either DeveloperToolError (Text, Aeson.Object)
checkDeveloperArguments box declared val = do
    let capability = required "capability" (OneOf (map capabilityToName (toolboxCapabilities box)))
        refuse = either (Left . ValidationError . invalidArguments) Right
    case val of
        Aeson.Object o
            | Just (Aeson.String name) <- KeyMap.lookup "capability" o ->
                when (isJust (disabledCapability (toolboxCapabilities box) name)) $ Left (CapabilityNotEnabledError name)
        _ -> Right ()
    given <- refuse (checkArgumentsAmong declared [capability] val)
    name <- case KeyMap.lookup "capability" given of
        Just (Aeson.String t) -> Right t
        _ -> refuse (Left (missingArgument "capability"))
    args <- refuse (checkArgumentsAmong declared (capability : maybe [] (capabilityArguments given) (capabilityFromName name)) val)
    when (name == "write-file-range" && not (has "session_id" args) && not (has "contentBlocks" args)) $
        refuse (Left (missingContentBlocks args))
    pure (name, args)

has :: Aeson.Key -> Aeson.Object -> Bool
has key o = maybe False (/= Aeson.Null) (KeyMap.lookup key o)

capabilityArguments :: Aeson.Object -> DeveloperToolCapability -> [Arg]
capabilityArguments given cap = case cap of
    DevToolShowSpec -> [required "spec_name" TextArg]
    DevToolReadFileRange ->
        [ required "path" FilledText
        , optional "ranges" TextArg
        , optional "session_id" TextArg
        , optional "metadata_only" BoolArg
        ]
    DevToolWriteFileRange ->
        [ -- Continuing or committing a session uses the path it was started with.
          if has "session_id" given then optional "path" TextArg else required "path" FilledText
        , optional "ranges" TextArg
        , optional "contentBlocks" (ListOf TextArg)
        , optional "expected_snapshot_ref" TextArg
        , optional "session_id" TextArg
        , optional "commit" BoolArg
        ]
    DevToolPatchFile -> [required "path" FilledText, required "patch" TextArg, optional "expected_snapshot_ref" TextArg]
    DevToolRestoreFile -> [required "path" FilledText, required "snapshot_ref" TextArg]
    DevToolListDirectory -> optional "path" TextArg : listingArguments
    DevToolTraverseDirectory -> required "path" FilledText : listingArguments
    DevToolSearchFiles ->
        [ required "pattern" TextArg
        , optional "path" TextArg
        , optional "regex" (OrAsString BoolArg)
        , optional "ignore_case" (OrAsString BoolArg)
        , optional "include_ignored" (OrAsString BoolArg)
        , optional "max_results" (OrAsString (WholeNumber Nothing))
        , optional "name_patterns" (OrAsString (ListOf TextArg))
        ]
    DevToolHelp -> []
    DevToolSnapshot -> []
    DevToolBuildCommand -> []
    DevToolValidateAgent -> []
    DevToolCreateAgent -> []
    DevToolCreateTool -> []

{- | The most common write-file-range mistake: @ranges@ without
@contentBlocks@. Shows both uses (replace and delete) on the call's own
ranges, with one block per range.
-}
missingContentBlocks :: Aeson.Object -> Text
missingContentBlocks args =
    missingArgument "contentBlocks"
        <> ": write-file-range needs an array of strings, one per range in 'ranges', even to delete lines. "
        <> "To replace the lines, give the new text: "
        <> example [jsonText (newText i) | i <- [1 .. n]]
        <> " (a block may hold several lines separated by \\n). "
        <> "To delete the lines, give an empty string per range: "
        <> example (replicate n "\"\"")
        <> "."
  where
    ranges = case KeyMap.lookup "ranges" args of
        Just (Aeson.String r)
            | shown <- Text.strip r
            , not (Text.null shown)
            , Text.length shown <= 60 ->
                shown
        _ -> "5"
    n = length (Text.splitOn "," ranges)
    jsonText :: Text -> Text
    jsonText = Text.decodeUtf8 . LByteString.toStrict . Aeson.encode
    example blocks = "{\"ranges\": " <> jsonText ranges <> ", \"contentBlocks\": [" <> Text.intercalate ", " blocks <> "]}"
    newText :: Int -> Text
    newText i = if n == 1 then "new text" else "new text " <> Text.pack (show i)
