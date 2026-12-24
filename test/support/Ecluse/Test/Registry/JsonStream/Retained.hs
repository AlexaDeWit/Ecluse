-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

{- | Reference readers over the json-stream parser. The production walks are checked against them, so the parser
combinators stay with the tests and the application reads through its lexer walks alone.
-}
module Ecluse.Test.Registry.JsonStream.Retained (
    readJsonStream,
    Members (..),
    everyMember,
    retainedValue,
    withinRetainedDepth,
    retainedScalar,
    retainedObjectWith,
    retainedArrayWith,
) where

import Data.Aeson (Value (..))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.HashMap.Strict qualified as HashMap
import Data.JsonStream.Parser qualified as J
import Data.Vector qualified as V

import Ecluse.Core.Registry.JsonStream (Steps (..), StreamResult, nestingLimit, readSteps)
import Ecluse.Core.Security (BodyLimit, LimitError)

-- | Fold each value the parser yields through the step, as 'readSteps' feeds it.
readJsonStream :: (Monad m) => BodyLimit -> J.Parser a -> (s -> a -> Either LimitError s) -> s -> m ByteString -> m (Either LimitError (StreamResult s))
readJsonStream bound parser step initial = readSteps (pure . runIdentity) bound (parserSteps initial (J.runParser parser))
  where
    parserSteps !acc = \case
        J.ParseYield value next -> either Refused (`parserSteps` next) (step acc value)
        J.ParseNeedData next -> NeedData (Identity . parserSteps acc . next)
        J.ParseFailed err -> Failed (toText err)
        J.ParseDone _ -> Finished acc

-- | Object member selection. Named members share each stored key across retained objects.
data Members
    = NamedMembers (HashMap Text (Key.Key, J.Parser Value))
    | EveryMember (J.Parser Value)

-- | Decode a retained field within a structural budget. Unknown fields never call this parser.
retainedValue :: Int -> J.Parser Value
retainedValue depth =
    withinRetainedDepth depth $
        retainedObjectWith
            (retainedArrayWith retainedScalar child)
            (everyMember child)
  where
    child = retainedValue (depth - 1)

-- | Charge the parsed value's own level, including empty containers. Children need one less level.
withinRetainedDepth :: Int -> J.Parser a -> J.Parser a
withinRetainedDepth budget parser
    | budget <= 0 = J.mapWithFailure (\() -> Left (toString nestingLimit)) (pure ())
    | otherwise = parser

-- | Retain every member with one parser, each under its own key.
everyMember :: J.Parser Value -> Members
everyMember = EveryMember

-- | Select object events before folding. The fallback handles scalars and other container shapes.
retainedObjectWith :: J.Parser Value -> Members -> J.Parser Value
retainedObjectWith fallback members = J.catMaybeI (foldRetained (objectEvents members <|> (OtherValue <$> fallback)))

-- | Select array events before folding. A container fallback must yield only its completed value.
retainedArrayWith :: J.Parser Value -> J.Parser Value -> J.Parser Value
retainedArrayWith fallback parser = J.catMaybeI (foldRetained (arrayEvents parser <|> (OtherValue <$> fallback)))

data RetainedEvent = BeginObject | ObjectField Key.Key Value | BeginArray | ArrayItem Value | OtherValue Value | EndContainer

data Retained = Missing | ObjectFields (KeyMap.KeyMap Value) | ArrayItems [Value] | ScalarValue Value

objectEvents :: Members -> J.Parser RetainedEvent
objectEvents members = J.objectFound BeginObject EndContainer (J.objectKeyValues (memberEvent members))

memberEvent :: Members -> Text -> J.Parser RetainedEvent
memberEvent = \case
    NamedMembers named -> \name -> maybe mempty (\(key, parser) -> ObjectField key <$> parser) (HashMap.lookup name named)
    EveryMember parser -> \name -> ObjectField (Key.fromText name) <$> parser

arrayEvents :: J.Parser Value -> J.Parser RetainedEvent
arrayEvents parser = J.arrayFound BeginArray EndContainer (ArrayItem <$> J.arrayOf parser)

-- The fallback contributes one completed value. Unmatched first shapes still skip their input.
foldRetained :: J.Parser RetainedEvent -> J.Parser (Maybe Value)
foldRetained = fmap finish . J.foldI collect Missing
  where
    collect _ BeginObject = ObjectFields mempty
    collect _ BeginArray = ArrayItems []
    collect (ObjectFields fields) (ObjectField key value) =
        ObjectFields (if KeyMap.member key fields then fields else KeyMap.insert key value fields)
    collect (ArrayItems values) (ArrayItem value) = ArrayItems (value : values)
    collect _ (OtherValue value) = ScalarValue value
    collect current _ = current
    finish Missing = Nothing
    finish (ObjectFields fields) = Just (Object fields)
    finish (ArrayItems values) = Just (Array (V.fromList (reverse values)))
    finish (ScalarValue value) = Just value

-- | Read a scalar without materialising an object or array when the field has the wrong shape.
retainedScalar :: J.Parser Value
retainedScalar = (String <$> J.string) <|> (Number <$> J.number) <|> (Bool <$> J.bool) <|> (Null <$ J.jNull)
