-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

{- | The exposition handle, the listener address reads, and the WAI application behind
"Ecluse.Runtime.Telemetry.Scrape", which documents the transport and re-exports the curated
surface. Importing this module opts out of that stability promise, the convention @text@ and
@bytestring@ use, so production code imports the public one.
-}
module Ecluse.Runtime.Telemetry.Scrape.Internal (
    -- * The collection handle
    MetricScrape (..),
    metricScrapeFor,
    scrapeSelected,

    -- * The dedicated listener
    ScrapeListener (..),
    scrapeListenerFrom,
    scrapeListenerWarnings,
    scrapeApplication,
    scrapeSettings,
    withScrapeListener,
) where

import Data.Vector (Vector)
import Data.Vector qualified as V
import Katip (LogEnv, Severity (ErrorS, InfoS, WarningS))
import Network.HTTP.Types (hContentType, status404)
import Network.Wai (Application, responseLBS)
import Network.Wai.Handler.Warp qualified as Warp
import System.Environment (getEnvironment)
import UnliftIO (catchAny)
import UnliftIO.Async (race, wait, withAsync)

import OpenTelemetry.Environment (MetricsExporterSelection (MetricsExporterPrometheus), lookupMetricsExporterSelection)
import OpenTelemetry.Exporter.Metric (ResourceMetricsExport)
import OpenTelemetry.Exporter.Prometheus.WAI (prometheusMiddleware)
import OpenTelemetry.MeterProvider (SdkMeterEnv, collectResourceMetrics)

import Ecluse.Core.Text (displayExceptionT)
import Ecluse.Runtime.Log (moduleLog)
import Ecluse.Runtime.Telemetry.Resolve (declaredEnv)

{- | One on-demand collection of the meter's current series. The substrate builds one only where
the operator asked for the scrape transport.
-}
newtype MetricScrape = MetricScrape
    { runMetricScrape :: IO (Vector ResourceMetricsExport)
    }

{- | Whether @OTEL_METRICS_EXPORTER@ names the Prometheus transport. It reads the SDK's own parse
of the variable, so the listener and the exporter the SDK resolves cannot disagree over one value.
-}
scrapeSelected :: IO Bool
scrapeSelected = (Just MetricsExporterPrometheus ==) <$> lookupMetricsExporterSelection

{- | Build the scrape handle, or 'Nothing' when the transport stayed on OTLP push. Collecting
beside the periodic reader is safe only under cumulative temporality: delta would split the points.
-}
metricScrapeFor :: SdkMeterEnv -> IO (Maybe MetricScrape)
metricScrapeFor meterEnv = do
    selected <- scrapeSelected
    pure (if selected then Just (MetricScrape collect) else Nothing)
  where
    collect :: IO (Vector ResourceMetricsExport)
    collect = V.fromList <$> collectResourceMetrics meterEnv

-- | Where the scrape listener binds.
data ScrapeListener = ScrapeListener
    { slHost :: Text
    -- ^ The bind address, loopback unless the operator widened it.
    , slPort :: Int
    -- ^ The TCP port, 9464 by the OpenTelemetry specification's default.
    }
    deriving stock (Eq, Show)

{- | Resolve the listener from an environment. The defaults reach no interface but the loopback,
so publishing the exposition any wider is an operator's deliberate act.
-}
scrapeListenerFrom :: [(String, String)] -> ScrapeListener
scrapeListenerFrom environment =
    ScrapeListener
        { slHost = fromMaybe defaultScrapeHost (declaredEnv hostVar environment)
        , slPort = case declaredPort environment of
            PortDeclared port -> port
            PortAbsent -> defaultScrapePort
            PortUnusable _ -> defaultScrapePort
        }

-- | The warnings this environment raises. 'withScrapeListener' surfaces them before it binds.
scrapeListenerWarnings :: [(String, String)] -> [Text]
scrapeListenerWarnings environment = case declaredPort environment of
    PortUnusable raw -> [unusablePortMessage raw]
    PortAbsent -> []
    PortDeclared _ -> []

-- What the operator's port variable amounts to. One reading feeds both the resolution and the
-- warning, so the two can never disagree about which values are usable.
data PortSource
    = PortAbsent
    | PortDeclared Int
    | PortUnusable Text

declaredPort :: [(String, String)] -> PortSource
declaredPort environment = case declaredEnv portVar environment of
    Nothing -> PortAbsent
    Just raw -> case readMaybe (toString raw) of
        Just port | isScrapeListenerPort port -> PortDeclared port
        _ -> PortUnusable raw

isScrapeListenerPort :: Int -> Bool
isScrapeListenerPort port = port == 0 || (port >= 1 && port <= 65535)

hostVar :: String
hostVar = "OTEL_EXPORTER_PROMETHEUS_HOST"

portVar :: String
portVar = "OTEL_EXPORTER_PROMETHEUS_PORT"

defaultScrapeHost :: Text
defaultScrapeHost = "localhost"

defaultScrapePort :: Int
defaultScrapePort = 9464

unusablePortMessage :: Text -> Text
unusablePortMessage raw =
    toText portVar
        <> " is not a port number ("
        <> raw
        <> "). Serving the scrape exposition on "
        <> show defaultScrapePort
        <> " instead."

{- | Answer @\/metrics@ with the Prometheus text exposition of the current series, and every other
path with a plain @404@. This is the whole surface of the dedicated listener.
-}
scrapeApplication :: MetricScrape -> Application
scrapeApplication scrape = prometheusMiddleware (runMetricScrape scrape) unmatchedPath

-- The listener serves one path, so anything else gets a body with nothing in it to parse.
unmatchedPath :: Application
unmatchedPath _request respond =
    respond (responseLBS status404 [(hContentType, "text/plain; charset=utf-8")] "Not Found\n")

{- | Run @act@ with the scrape listener alive when the transport selected one, and unchanged when
it did not. A listener that cannot bind is reported and abandoned, never a failed boot.
-}
withScrapeListener :: LogEnv -> Maybe MetricScrape -> IO a -> IO a
withScrapeListener _ Nothing act = act
withScrapeListener logEnv (Just scrape) act = do
    environment <- getEnvironment
    traverse_ (scrapeLog logEnv WarningS) (scrapeListenerWarnings environment)
    bound <- newEmptyMVar
    withAsync (runScrapeListener logEnv (scrapeListenerFrom environment) scrape bound) $ \started -> do
        -- Whichever lands first: the port is bound, or the attempt gave up and logged. Racing
        -- them is what keeps a bind failure from parking the caller on a signal never sent.
        _ <- race (wait started) (takeMVar bound)
        act

runScrapeListener :: LogEnv -> ScrapeListener -> MetricScrape -> MVar () -> IO ()
runScrapeListener logEnv listener scrape bound =
    Warp.runSettings settings (scrapeApplication scrape)
        `catchAny` (say ErrorS . failedMessage listener)
  where
    settings = Warp.setBeforeMainLoop (say InfoS (boundMessage listener) >> putMVar bound ()) (scrapeSettings listener)

    say :: Severity -> Text -> IO ()
    say = scrapeLog logEnv

-- | The @warp@ settings of the dedicated listener.
scrapeSettings :: ScrapeListener -> Warp.Settings
scrapeSettings listener =
    Warp.setPort (slPort listener)
        -- An empty server name, as on the proxy listener, so a scrape does not name the warp version.
        . Warp.setServerName ""
        . Warp.setHost (fromString (toString (slHost listener)))
        -- Every read counts as activity, as on the proxy listener. Otherwise warp closes a scraper's connection in use.
        . Warp.setSlowlorisSize 1
        $ Warp.defaultSettings

-- The @module@ key names the public module, not this one, because operators filter on it.
scrapeLog :: LogEnv -> Severity -> Text -> IO ()
scrapeLog logEnv = moduleLog logEnv "Ecluse.Runtime.Telemetry.Scrape"

-- The bind line states what the exposition carries, because the posture is the operator's to hold.
boundMessage :: ScrapeListener -> Text
boundMessage listener =
    "prometheus scrape exposition listening on "
        <> address listener
        <> ". It carries host, process, and cloud identity, so keep the port inside your network."

failedMessage :: ScrapeListener -> SomeException -> Text
failedMessage listener failure =
    "prometheus scrape exposition could not listen on "
        <> address listener
        <> ". Serving continues without it: "
        <> displayExceptionT failure

address :: ScrapeListener -> Text
address listener = slHost listener <> ":" <> show (slPort listener)
