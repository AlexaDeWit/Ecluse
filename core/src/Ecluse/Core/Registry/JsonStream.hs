-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

{- | Incremental registry extraction within a decompressed body ceiling.
The maintained lexer copies decoded strings and keys into owned arrays, including
chunk-spanning tokens. Opaque cursors can retain input slices until the walk advances.
-}
module Ecluse.Core.Registry.JsonStream (
    -- * Bounded reads
    StreamResult (..),
    Steps (..),
    Step,
    readSteps,
    readStepsWithEnd,
    maxChunkBytes,

    -- * Retained values
    nestingLimit,
    isNestingLimit,
    isJsonSpace,
) where

import Data.ByteString qualified as BS

import Ecluse.Core.Registry (ParseError (..))
import Ecluse.Core.Security (BodyLimit, LimitError (BodyTooLarge), bodyLimitBytes)

-- | Extracted data and the size of the complete decompressed source, including ignored fields.
data StreamResult a = StreamResult
    { streamValue :: Either ParseError a
    , streamBytes :: Int
    }
    deriving stock (Eq, Show)

-- | A suspended, failed, refused or finished read. Writing reads resume in their own effect.
data Steps m s
    = NeedData (ByteString -> m (Steps m s))
    | Failed Text
    | Refused LimitError
    | Finished s

-- | A read with no effect of its own.
type Step = Steps Identity

-- | Enforce the body ceiling with pieces of at most 32 KiB, then drain until an empty chunk ends the body.
readSteps :: (Monad n) => (forall a. m a -> n a) -> BodyLimit -> Steps m s -> n ByteString -> n (Either LimitError (StreamResult s))
readSteps run = readStepsWithEnd run pure

-- | Finalise a framed read at EOF without feeding an invented source byte to its consumer.
readStepsWithEnd :: (Monad n) => (forall a. m a -> n a) -> (Steps m s -> n (Steps m s)) -> BodyLimit -> Steps m s -> n ByteString -> n (Either LimitError (StreamResult s))
readStepsWithEnd run end bound start readChunk = go 0 start
  where
    go !seen step = case step of
        Refused fault -> pure (Left fault)
        Failed err -> pure (Right (StreamResult (Left (ParseError err)) seen))
        _ -> do
            chunk <- readChunk
            if BS.null chunk
                then do
                    ended <- end step
                    pure $ case ended of
                        Refused fault -> Left fault
                        Failed err -> Right (StreamResult (Left (ParseError err)) seen)
                        _ -> Right (StreamResult (finish ended) seen)
                else
                    if BS.length chunk > bodyLimitBytes bound - seen
                        then pure (Left (BodyTooLarge bound))
                        else feed (seen + BS.length chunk) step chunk
    feed seen step chunk = case step of
        NeedData next
            | not (BS.null chunk) -> do
                let (piece, remaining) = BS.splitAt maxChunkBytes chunk
                resumed <- run (next piece)
                feed seen resumed remaining
        _ -> go seen step
    finish = \case
        Finished result -> Right result
        _ -> Left (ParseError "incomplete registry JSON")

-- | The parse error that marks a retained value past its structural budget.
nestingLimit :: Text
nestingLimit = "retained JSON nesting limit"

-- | Distinguish a retained-depth refusal from malformed JSON.
isNestingLimit :: ParseError -> Bool
isNestingLimit (ParseError message) = message == nestingLimit

-- | JSON permits only space, tab, CR and LF as whitespace.
isJsonSpace :: Word8 -> Bool
isJsonSpace byte = byte == 32 || byte == 10 || byte == 13 || byte == 9

-- | The largest piece of a chunk a read feeds its consumer at once.
maxChunkBytes :: Int
maxChunkBytes = 32768
