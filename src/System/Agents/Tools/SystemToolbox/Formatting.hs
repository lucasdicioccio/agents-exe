{-# LANGUAGE OverloadedStrings #-}

{- | Result formatting utilities for the SystemToolbox.

This module provides functions to format query results as JSON
for LLM consumption.
-}
module System.Agents.Tools.SystemToolbox.Formatting (
    -- * Result formatting
    formatResults,
) where

import qualified Data.Aeson as Aeson
import Data.ByteString.Char8 (ByteString)
import qualified Data.ByteString.Lazy as LByteString

import System.Agents.Tools.SystemToolbox.Types (QueryResult)

{- | Format query results as JSON.

Returns a ByteString containing a JSON object with:
* "capability": The capability name
* "data": The capability data
* "executionTime": Execution time in seconds
* "note": What the reader has to know about the data, when there is something

Example output:

> {
>   "capability": "date",
>   "data": {
>     "utc": "2024-01-15T10:30:00.123456Z",
>     "local": "2024-01-15T11:30:00.123456",
>     "weekday": "Monday",
>     "timezone": "CET",
>     "timezoneOffset": "+0100"
>   },
>   "executionTime": 0.001
> }
-}
formatResults :: QueryResult -> ByteString
formatResults = LByteString.toStrict . Aeson.encode
