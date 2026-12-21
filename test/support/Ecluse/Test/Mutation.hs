-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

{- | Damage real documents and hold a parser that reads untrusted bytes to an answer. Each draw is a
seed as it is, a seed under one to four mutations, or random bytes. The parser must return a result
or a typed refusal, render it without an exception, and finish within 'parseDeadline'. The property
covers both outcomes, so it cannot pass on refusals alone.

docs/testing.md, "Damaged input", says how to run the tier longer.

'parseDeadline' bounds a parser that allocates. A loop that never allocates, or a long foreign
call, cannot be interrupted, and shows only as a stalled suite.
-}
module Ecluse.Test.Mutation (
    survivesDamage,
    survivesDamageWith,
    damageShrinks,
) where

import Data.ByteString qualified as BS
import Data.Text qualified as T
import Hedgehog (Gen, PropertyT, annotate, cover, evalIO, failure, forAllWith)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import UnliftIO (timeout)
import UnliftIO.Exception (evaluate, tryAny)

-- | Draw an input from the seeds: a fifth unchanged, most damaged, and a few random bytes.
genDamaged :: NonEmpty ByteString -> Gen ByteString
genDamaged seeds =
    Gen.frequency
        [ (2, seed)
        , (7, seed >>= damaged)
        , (1, Gen.bytes (Range.linear 0 1024))
        ]
  where
    seed = Gen.element (toList seeds)
    damaged start = do
        rounds <- Gen.int (Range.linear 1 4)
        foldlM (\bytes () -> mutation seeds bytes) start (replicate rounds ())

{- One mutation: cut the input short, overwrite or flip bytes, insert, delete or repeat a span,
splice another seed in, or repeat one byte or an opener deep enough to reach a nesting bound. -}
mutation :: NonEmpty ByteString -> ByteString -> Gen ByteString
mutation seeds bytes =
    Gen.choice
        [ BS.take <$> position <*> pure bytes
        , overwrite <$> position <*> Gen.bytes (Range.linear 1 8)
        , overwrite <$> position <*> (BS.replicate <$> Gen.int (Range.linear 1 8) <*> Gen.element [0, 255])
        , insert <$> position <*> Gen.bytes (Range.linear 1 32)
        , delete <$> position <*> Gen.int (Range.linear 1 64)
        , repeated
        , spliced
        , deepened
        ]
  where
    size = BS.length bytes
    position = Gen.int (Range.constant 0 size)
    overwrite at patch = BS.take at bytes <> patch <> BS.drop (at + BS.length patch) bytes
    insert at extra = BS.take at bytes <> extra <> BS.drop at bytes
    delete at count = BS.take at bytes <> BS.drop (at + count) bytes
    -- A repeated span duplicates keys, members, parts and headers.
    repeated = do
        at <- position
        width <- Gen.int (Range.linear 1 256)
        copies <- Gen.int (Range.linear 1 8)
        pure (insert at (stimes copies (BS.take width (BS.drop at bytes))))
    spliced = do
        other <- Gen.element (toList seeds)
        cut <- position
        from <- Gen.int (Range.constant 0 (BS.length other))
        pure (BS.take cut bytes <> BS.drop from other)
    deepened = do
        at <- position
        opener <- Gen.element (BS.take 1 (BS.drop at bytes) : ["[", "{", "[\x06"])
        depth <- Gen.int (Range.exponential 1 4096)
        pure (insert at (stimes depth (if BS.null opener then "[" else opener)))

{- | One damaged input through the parser. It must answer within 'parseDeadline' with a result or a
refusal, and the rendering must finish without an exception, which forces the whole answer.
-}
survivesDamage :: (Show refusal) => NonEmpty ByteString -> (result -> Text) -> (ByteString -> IO (Either refusal result)) -> PropertyT IO ()
survivesDamage = survivesDamageWith isLeft

{- | 'survivesDamage' for a reader that drops a malformed entry and keeps the rest, where the
covered outcomes are a clean read and a read that refused or dropped something.
-}
survivesDamageWith :: (Show refusal) => (Either refusal result -> Bool) -> NonEmpty ByteString -> (result -> Text) -> (ByteString -> IO (Either refusal result)) -> PropertyT IO ()
survivesDamageWith refusedOrDropped seeds render parse = do
    input <- forAllWith described (genDamaged seeds)
    outcome <- evalIO (timeout parseDeadline (tryAny (parse input >>= \answer -> answer <$ evaluate (T.length (rendered answer)))))
    case outcome of
        Nothing -> annotate ("the parser gave no answer within " <> show (parseDeadline `div` 1_000_000) <> " seconds") >> failure
        Just (Left fault) -> annotate ("the parser threw: " <> displayException fault) >> failure
        Just (Right answer) -> do
            cover 5 "accepted" (not (refusedOrDropped answer))
            cover 5 "refused" (refusedOrDropped answer)
  where
    rendered = either (toText @String . show) render
    described input = show (BS.length input) <> " bytes, starting " <> show (BS.take 160 input)

-- | Microseconds a parser may take over one input, far above any honest parse of these seeds.
parseDeadline :: Int
parseDeadline = 10_000_000

{- | The shrink limit for a damaged-input property. Each shrink of an input that hangs costs a whole
'parseDeadline', so an unbounded shrink would outlast the CI job before it reported the hang.
-}
damageShrinks :: Int
damageShrinks = 30
