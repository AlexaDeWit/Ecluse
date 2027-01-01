-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

-- | The PEP 508 dependencies of an upload, read only far enough to tell a version requirement from a direct URL.
module Ecluse.Core.Registry.PyPI.Publish.Requirement (checkRequirement, unreadableRequirement) where

import Data.Text qualified as T

import Ecluse.Core.Registry (ParseError, parseRefusal)
import Ecluse.Core.Registry.PyPI.Project (projectName)
import Ecluse.Core.Text (isAsciiAlphaNum)

{- | Refuse a @requires_dist@ value that names a URL, which a client would fetch from outside this proxy.
Anything that is not plainly a name with a version requirement is refused too. A marker names no source, so it
passes unread. A line break is refused anywhere, because a store may copy the value into a file of header lines.
-}
checkRequirement :: Text -> Either ParseError ()
checkRequirement raw = do
    let (name, afterName) = T.span nameChar (T.strip raw)
    whenLeft_ (projectName name) (const (parseRefusal (unreadableRequirement Nothing)))
    let unreadable = parseRefusal (unreadableRequirement (Just name))
    when (T.any (`elem` ("\r\n" :: String)) raw) unreadable
    requirement <- maybe unreadable Right (afterExtras (T.stripStart afterName))
    if "@" `T.isPrefixOf` requirement
        then parseRefusal ("the upload's dependency '" <> name <> "' in requires_dist names a URL, which a client would fetch from outside this proxy: depend on a version this proxy serves")
        else unless (isVersionRequirement (T.strip (T.takeWhile (/= ';') requirement))) unreadable

-- | The @400@ reason for a @requires_dist@ value that is not a PEP 508 version requirement, with its name when that could be read.
unreadableRequirement :: Maybe Text -> Text
unreadableRequirement name =
    "the upload's requires_dist holds a value" <> maybe "" (\known -> " for '" <> known <> "'") name <> " that is not a PEP 508 version requirement"

nameChar :: Char -> Bool
nameChar c = isAsciiAlphaNum c || c `elem` ("-_." :: String)

-- What follows an optional bracketed list of extras, or nothing when the list is malformed.
afterExtras :: Text -> Maybe Text
afterExtras text = case T.stripPrefix "[" text of
    Nothing -> Just text
    Just list -> do
        let (extras, closed) = T.breakOn "]" list
        guard (T.null (T.strip extras) || all (isExtra . T.strip) (T.splitOn "," extras))
        T.stripStart <$> T.stripPrefix "]" closed
  where
    isExtra extra = not (T.null extra) && T.all nameChar extra

-- Comma-separated comparisons, which older tools wrap in parentheses. Python's packaging library also reads one trailing comma.
isVersionRequirement :: Text -> Bool
isVersionRequirement text = T.null bare || all (isComparison . T.strip) (T.splitOn "," (fromMaybe bare (T.stripSuffix "," bare)))
  where
    bare = T.strip (fromMaybe text (T.stripSuffix ")" =<< T.stripPrefix "(" text))

isComparison :: Text -> Bool
isComparison text = case mapMaybe (`T.stripPrefix` text) ["===", "==", "~=", "!=", "<=", ">=", "<", ">"] of
    version : _ -> not (T.null (T.strip version)) && T.all versionChar (T.strip version)
    [] -> False
  where
    versionChar c = isAsciiAlphaNum c || c `elem` ("-_.*+!" :: String)
