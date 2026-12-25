-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

-- | Shared text parsing contracts, the ASCII alphanumeric class and text storage.
module Ecluse.Core.TextSpec (spec) where

import Data.Char (isAlphaNum, isAscii, toUpper)
import Data.Text qualified as T
import Hedgehog (cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Hspec
import Test.Hspec.Hedgehog (hedgehog)

import Ecluse.Core.Security (hostPortAddress)
import Ecluse.Core.Text (afterFirst, httpPrefix, httpsPrefix, isAsciiAlphaNum, isPrefixOfLowered, joinAlternatives, joinUrlPath, nonBlank, readDecimalText, readHexText, resolveReference, stripTrailingSlash, textStorageBytes, toLowerUnlessAsciiUnchanged, urlFilename, urlFilenameComponent)

spec :: Spec
spec = do
    nonBlankSpec
    trailingSlashSpec
    joinUrlPathSpec
    resolveReferenceSpec
    urlFilenameSpec
    urlFilenameComponentSpec
    afterFirstSpec
    isPrefixOfLoweredSpec
    toLowerUnlessAsciiUnchangedSpec
    isAsciiAlphaNumSpec
    readDecimalTextSpec
    readHexTextSpec
    textStorageSpec
    joinAlternativesSpec

joinAlternativesSpec :: Spec
joinAlternativesSpec = describe "joinAlternatives" $
    for_ [([], ""), (["a"], "a"), (["a", "b"], "a or b"), (["a", "b", "c"], "a, b or c")] $ \(items, joined) ->
        it ("joins " <> show items <> " as " <> show joined) $
            joinAlternatives items `shouldBe` joined

afterFirstSpec :: Spec
afterFirstSpec = describe "afterFirst" $ do
    it "returns the text after the needle's first occurrence, never a later one" $
        afterFirst "://" "https://169.254.169.254/x?u=https://registry.npmjs.org"
            `shouldBe` "169.254.169.254/x?u=https://registry.npmjs.org"

    it "returns the whole input when the needle is absent" $
        afterFirst "://" "registry.npmjs.org:443" `shouldBe` "registry.npmjs.org:443"

isPrefixOfLoweredSpec :: Spec
isPrefixOfLoweredSpec = describe "isPrefixOfLowered" $ do
    -- Lowering each Char on its own to one or more Chars makes a prefix's lowering decide the
    -- whole text's, whatever the case tables map.
    describe "rests on text lowering each Char on its own" $ do
        it "to at least one Char" $
            filter (T.null . lowerOne) [minBound .. maxBound] `shouldBe` []

        it "the same beside itself as alone" $
            filter (\c -> T.toLower (T.pack [c, c]) /= lowerOne c <> lowerOne c) [minBound .. maxBound] `shouldBe` []

        it "the same after and before a letter as alone" $
            filter (\c -> T.toLower (T.pack ['a', c]) /= "a" <> lowerOne c || T.toLower (T.pack [c, 'a']) /= lowerOne c <> "a") [minBound .. maxBound]
                `shouldBe` []

    it "matches each scheme prefix whole, and not one character short" $ do
        isPrefixOfLowered httpsPrefix "HTTPS://x" `shouldBe` True
        isPrefixOfLowered httpsPrefix "HTTPS:/x" `shouldBe` False
        isPrefixOfLowered httpPrefix "HTTP://x" `shouldBe` True
        isPrefixOfLowered httpPrefix "HTTP:/x" `shouldBe` False

    it "agrees with lowering the whole text, including characters that lower to several" $
        hedgehog $ do
            (prefix, spelled) <- forAll (Gen.element [(httpsPrefix, "https://"), (httpPrefix, "http://")])
            -- Half the leads spell the drawn prefix. Left to two uniform draws, the label fires one test in six
            -- and falls under its 5% bar about once in 10,000 runs.
            lead <- forAll (Gen.choice [T.pack <$> traverse (\c -> Gen.element [c, toUpper c]) (T.unpack spelled), Gen.element ["", "HTTPS://", "hTtP://", "HTTPS:", "\x130", "\x212A"]])
            rest <- forAll (Gen.text (Range.linear 0 8) (Gen.frequency [(4, Gen.element ("hHtTpPsS:/ i\x130\x212A" :: String)), (1, Gen.unicode)]))
            let t = lead <> rest
                expected = spelled `T.isPrefixOf` T.toLower t
            cover 5 "the prefix begins the lowered text" expected
            isPrefixOfLowered prefix t === expected
  where
    lowerOne = T.toLower . T.singleton

isAsciiAlphaNumSpec :: Spec
isAsciiAlphaNumSpec =
    describe "isAsciiAlphaNum" $
        it "is isAscii && isAlphaNum, over ASCII and over the whole code-point range" $
            hedgehog $ do
                -- Gen.unicodeAll draws an ASCII character about once in ten thousand, so the
                -- ASCII half of the law needs a generator of its own to be exercised at all.
                c <- forAll (Gen.choice [Gen.ascii, Gen.unicodeAll])
                isAsciiAlphaNum c === (isAscii c && isAlphaNum c)

readDecimalTextSpec :: Spec
readDecimalTextSpec = describe "readDecimalText" $ do
    it "reads a bare decimal run, leading zeros included" $ do
        readDecimalText "1234567890" `shouldBe` Just (1234567890 :: Integer)
        readDecimalText "0" `shouldBe` Just (0 :: Integer)
        readDecimalText "007" `shouldBe` Just (7 :: Integer)

    it "refuses an empty run, a sign, and a fractional value" $ do
        readDecimalText @Integer "" `shouldBe` Nothing
        readDecimalText @Integer "-123" `shouldBe` Nothing
        readDecimalText @Integer "+123" `shouldBe` Nothing
        readDecimalText @Integer "123.456" `shouldBe` Nothing

    it "refuses trailing or interior text" $ do
        readDecimalText @Integer "123a456" `shouldBe` Nothing
        readDecimalText @Integer "123 456" `shouldBe` Nothing
        readDecimalText @Integer "12s" `shouldBe` Nothing

    -- The forms 'readMaybe' accepts and this refuses. A config numeric and a network
    -- literal take one spelling of a number, so 0x10 is not 16 and (5) is not 5.
    it "refuses the base prefixes, padding, and brackets that readMaybe accepts" $ do
        readDecimalText @Integer "0x10" `shouldBe` Nothing
        readDecimalText @Integer "0o10" `shouldBe` Nothing
        readDecimalText @Integer "  5" `shouldBe` Nothing
        readDecimalText @Integer "5  " `shouldBe` Nothing
        readDecimalText @Integer "(5)" `shouldBe` Nothing

readHexTextSpec :: Spec
readHexTextSpec = describe "readHexText" $ do
    it "reads a bare hex run in either case" $ do
        readHexText "0123456789abcdef" `shouldBe` Just (81985529216486895 :: Integer)
        readHexText "ABCDEF" `shouldBe` Just (11259375 :: Integer)
        readHexText "aBcDeF" `shouldBe` Just (11259375 :: Integer)
        readHexText "f" `shouldBe` Just (15 :: Integer)

    it "refuses an empty run, a sign, and a non-hex character" $ do
        readHexText @Integer "" `shouldBe` Nothing
        readHexText @Integer "-1a" `shouldBe` Nothing
        readHexText @Integer "g" `shouldBe` Nothing
        readHexText @Integer "abc-def" `shouldBe` Nothing
        readHexText @Integer "abc def" `shouldBe` Nothing
        readHexText @Integer "0123456789abcdefg" `shouldBe` Nothing

    -- Data.Text.Read.hexadecimal takes the prefix. A caller that read one strips it and
    -- decides for itself, so an IPv6 group spelled 0x1a stays malformed.
    it "refuses the 0x prefix in either case" $ do
        readHexText @Integer "0x1a" `shouldBe` Nothing
        readHexText @Integer "0X1a" `shouldBe` Nothing

nonBlankSpec :: Spec
nonBlankSpec = describe "nonBlank" $ do
    it "treats the empty string as absent" $
        nonBlank "" `shouldBe` Nothing

    it "treats an all-whitespace value as absent" $
        nonBlank "   \t\n " `shouldBe` Nothing

    it "trims surrounding whitespace from a present value" $
        nonBlank "  api  " `shouldBe` Just "api"

    it "keeps internal whitespace untouched" $
        nonBlank "  a b  " `shouldBe` Just "a b"

    it "returns a value with no surrounding whitespace unchanged" $
        nonBlank "ecluse" `shouldBe` Just "ecluse"

trailingSlashSpec :: Spec
trailingSlashSpec = describe "stripTrailingSlash" $ do
    it "drops a single trailing slash" $
        stripTrailingSlash "https://host/" `shouldBe` "https://host"

    it "leaves a base without a trailing slash untouched" $
        stripTrailingSlash "https://host" `shouldBe` "https://host"

    it "drops every trailing slash" $
        stripTrailingSlash "https://r.example//" `shouldBe` "https://r.example"

    it "leaves an interior slash untouched" $
        stripTrailingSlash "https://host/path" `shouldBe` "https://host/path"

joinUrlPathSpec :: Spec
joinUrlPathSpec = describe "joinUrlPath" $ do
    it "joins a base and a path with exactly one slash" $
        joinUrlPath "https://host" "pkg" `shouldBe` "https://host/pkg"

    it "tolerates a trailing slash on the base without doubling the separator" $
        joinUrlPath "https://host/" "pkg" `shouldBe` "https://host/pkg"

    it "joins under a base written with several trailing slashes" $
        joinUrlPath "https://r.example//" "pkg" `shouldBe` "https://r.example/pkg"

    it "appends the path verbatim" $
        joinUrlPath "https://host" "@scope%2Fname" `shouldBe` "https://host/@scope%2Fname"

resolveReferenceSpec :: Spec
resolveReferenceSpec = describe "resolveReference" $ do
    let index = "https://acme.test/pypi/read/simple/demo/"
    -- The first is the form CodeArtifact documents, and the second the one PEP 503 indexes use most.
    for_
        [ ("2.32.3/demo-2.32.3.whl", "https://acme.test/pypi/read/simple/demo/2.32.3/demo-2.32.3.whl")
        , ("../../packages/ab/demo.whl#sha256=ff", "https://acme.test/pypi/read/packages/ab/demo.whl#sha256=ff")
        , ("./demo.whl", "https://acme.test/pypi/read/simple/demo/demo.whl")
        , ("/files/../demo.whl?download=a:b", "https://acme.test/demo.whl?download=a:b")
        , ("../../../../../../demo.whl", "https://acme.test/demo.whl")
        ]
        $ \(reference, resolved) ->
            it ("resolves " <> toString reference) $ resolveReference index reference `shouldBe` resolved

    for_ ["https://files.test/a/../demo.whl", "http://acme.test/demo.whl", "//files.test/demo.whl", "data:demo.whl", "?file=demo.whl", "#demo.whl", ""] $ \reference ->
        it ("leaves " <> show reference <> " as written") $ resolveReference index reference `shouldBe` reference

    it "reads the document's directory without its query, and an address without a path as the root" $ do
        resolveReference "https://acme.test/simple/demo?format=a/b" "demo.whl" `shouldBe` "https://acme.test/simple/demo.whl"
        resolveReference "https://acme.test" "demo.whl" `shouldBe` "https://acme.test/demo.whl"

    it "never leaves the document's own authority for a relative address" $
        for_ ["@evil.test/demo.whl", "\\evil.test\\demo.whl", ".evil.test/demo.whl"] $ \reference ->
            hostPortAddress (resolveReference "https://acme.test/simple/" reference) `shouldSatisfy` (`elem` [hostPortAddress "https://acme.test", Nothing])

urlFilenameSpec :: Spec
urlFilenameSpec = describe "urlFilename" $ do
    it "returns the segment after the last slash" $
        urlFilename "https://host/thing/-/thing-1.0.0.tgz" `shouldBe` Just "thing-1.0.0.tgz"

    it "returns the whole string when it carries no slash" $
        urlFilename "thing-1.0.0.tgz" `shouldBe` Just "thing-1.0.0.tgz"

    it "is absent when the string ends in a slash" $
        urlFilename "https://host/thing/" `shouldBe` Nothing

    it "is absent for the empty string" $
        urlFilename "" `shouldBe` Nothing

    for_ ["a\\..\\..\\x", ".", "..", "bad\nname", "bad\0name"] $ \filename ->
        it ("refuses the unsafe filename " <> show filename) $
            urlFilename ("https://host/" <> filename) `shouldBe` Nothing

    for_ ["%2e", "%2E", ".%2e", "%2E.", "%2e%2e", "%2E%2e", "a%2fb", "a%2Fb", "a%5cb", "a%5Cb", "bad%00name", "bad%0Aname", "%ff", "%c0%ae"] $ \filename ->
        it ("refuses the once-decoded unsafe filename " <> show filename) $
            urlFilename ("https://host/" <> filename) `shouldBe` Nothing

    for_ ["archive..tgz", ".hidden", "two words.tgz", "%2e%2e.tgz", "two%20words.tgz", "caf%C3%A9.tgz", "name+tag.tgz", "%252e%252e", "%252f", "%255c", "literal%", "literal%2", "literal%zz"] $ \filename ->
        it ("keeps the valid filename " <> show filename) $
            urlFilename ("https://host/" <> filename <> "?sig=abc#hash") `shouldBe` Just filename

    it "drops a query string, as a presigned artifact URL carries" $
        urlFilename "https://cdn.host/f/thing-1.0.0.tgz?X-Amz-Signature=deadbeef"
            `shouldBe` Just "thing-1.0.0.tgz"

    it "drops a fragment, as a PEP 503 file URL carries" $
        urlFilename "https://files.host/f/thing-1.0.0.tar.gz#sha256=deadbeef"
            `shouldBe` Just "thing-1.0.0.tar.gz"

    it "drops both when the URL carries a query and a fragment" $
        urlFilename "https://cdn.host/f/thing-1.0.0.tgz?sig=abc#sha256=deadbeef"
            `shouldBe` Just "thing-1.0.0.tgz"

    it "cuts the query before the final slash, so a slash inside it cannot become the filename" $
        urlFilename "https://cdn.host/f/thing-1.0.0.tgz?redirect=https://evil.host/other.tgz"
            `shouldBe` Just "thing-1.0.0.tgz"

    it "is absent when the path ends in a slash before the query" $
        urlFilename "https://cdn.host/f/?sig=abc" `shouldBe` Nothing

urlFilenameComponentSpec :: Spec
urlFilenameComponentSpec = describe "urlFilenameComponent" $ do
    for_ ["", ".", "..", "a\\b", "a\nb", "%2e", "..%2Fx", "name+tag.tgz"] $ \filename ->
        it ("extracts the raw component without validation: " <> show filename) $
            urlFilenameComponent ("https://host/a/" <> filename <> "?redirect=/other#hash") `shouldBe` filename

    it "extracts a bare filename without a URL prefix" $
        urlFilenameComponent "..%2Fx" `shouldBe` "..%2Fx"

    it "returns an empty component for an empty URL" $
        urlFilenameComponent "" `shouldBe` ""

textStorageSpec :: Spec
textStorageSpec =
    describe "textStorageBytes" $
        it "counts the whole array behind a slice" $
            textStorageBytes (T.take 3 (T.drop 2 "prefixed")) `shouldBe` 8

toLowerUnlessAsciiUnchangedSpec :: Spec
toLowerUnlessAsciiUnchangedSpec = describe "toLowerUnlessAsciiUnchanged" $ do
    it "agrees with pinned text lowercase for every Char" $
        filter (\c -> let t = T.singleton c in toLowerUnlessAsciiUnchanged t /= T.toLower t) [minBound .. maxBound]
            `shouldBe` []

    it "agrees on every ASCII character at each position and on Unicode casing boundaries" $
        forM_ (map T.singleton ['\0' .. '\x7f'] <> ["", "\x130", "\x212a", "\x3a3", "\x10400", "\x1f600", "caf\xe9"]) $ \part ->
            forM_ [part <> "abc", "a" <> part <> "bc", "abc" <> part, T.replicate 3 part] $ \t ->
                toLowerUnlessAsciiUnchanged t `shouldBe` T.toLower t

    it "retains the original storage for a lowercase ASCII slice" $ do
        let backing = "prefix.files.pythonhosted.org" <> T.replicate 4096 "x"
            host = T.take 20 (T.drop 7 backing)
        toLowerUnlessAsciiUnchanged host `shouldBe` T.toLower host
        textStorageBytes (toLowerUnlessAsciiUnchanged host) `shouldBe` textStorageBytes backing

    it "agrees with pinned text lowercase on generated ASCII and Unicode texts" $
        hedgehog $ do
            t <- forAll (Gen.text (Range.linear 0 100) (Gen.choice [Gen.ascii, Gen.unicodeAll]))
            toLowerUnlessAsciiUnchanged t === T.toLower t
