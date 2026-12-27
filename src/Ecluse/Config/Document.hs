-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

-- | The check that an operator's YAML document says each thing once, before any layer merges over it.
module Ecluse.Config.Document (repeatedKeys) where

import Data.Aeson (Value)
import Data.Aeson.Types (JSONPath, formatRelativePath)
import Data.Yaml.Internal (Warning (DuplicateKey), decodeHelper_)
import Text.Libyaml qualified as Libyaml

{- | Each key the document writes twice in one mapping, as the path an operator reads. The decoder
keeps the last one, so a second @rules@ block would otherwise drop the first one's denies in
silence. Text that is no YAML yields nothing here, because the load refuses it with its own reason.
-}
repeatedKeys :: ByteString -> IO [Text]
repeatedKeys document =
    decodeHelper_ (Libyaml.decode document) <&> \case
        Left _ -> []
        Right (warnings, _ :: Value) -> ordNub [rendered path | DuplicateKey path <- reverse warnings]
  where
    rendered :: JSONPath -> Text
    rendered = toText . dropWhile (== '.') . formatRelativePath
