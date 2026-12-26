-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

{- | The provider construction, the lifecycle bracket and the exporter wrappers behind
"Ecluse.Runtime.Telemetry", which documents the substrate and re-exports the curated surface.
Importing this module opts out of that stability promise, the convention @text@ and @bytestring@
use, so production code imports the public one.
-}
module Ecluse.Runtime.Telemetry.Internal (
    -- * Master switch
    TelemetrySwitch (..),
    parseTelemetrySwitch,

    -- * The telemetry handle
    Telemetry (..),
    TelemetryProviders (..),
    telemetryDisabled,
    telemetryEnabled,
    telemetryTracerProvider,
    telemetryMeterProvider,

    -- * Lifecycle
    withTelemetry,
    shutdownWithin,
    initializeObservedOpenTelemetryWith,
    initializeMeterWorkers,

    -- * Export-failure observation (exporter wrappers)
    observeSpanExporter,
    observeMetricExporter,
) where

import Control.Concurrent.STM (check, orElse, registerDelay)
import Control.Exception qualified as Exception
import Katip (LogEnv, Severity (WarningS))
import OpenTelemetry.Environment (lookupBooleanEnv)
import OpenTelemetry.Exporter.Metric (MetricExporter (..))
import OpenTelemetry.Exporter.OTLP.Span (loadExporterEnvironmentVariables, otlpExporter)
import OpenTelemetry.Exporter.Span (SpanExporter (..))
import OpenTelemetry.Log (initializeGlobalLoggerProvider, shutdownLoggerProvider)
import OpenTelemetry.Log.Core (LoggerProvider)
import OpenTelemetry.Metric (
    MeterProvider (..),
    PeriodicMetricReaderHandle (stopPeriodicMetricReader),
    createMeterProvider,
    defaultSdkMeterProviderOptions,
    forkPeriodicMetricReader,
    noopMeterProvider,
    periodicMetricReaderOptionsFromEnv,
    resolveMetricExporter,
    setGlobalMeterProvider,
    shutdownMeterProvider,
 )
import OpenTelemetry.Propagator (setGlobalTextMapPropagator)
import OpenTelemetry.Registry (registerSpanExporterFactory)
import OpenTelemetry.Resource (materializeResources, mergeResources, mkResource)
import OpenTelemetry.Resource.Detect (detectBuiltInResources, detectResourceAttributes)
import OpenTelemetry.SDK (OTelSignals (..))
import OpenTelemetry.Trace (
    TracerProvider,
    TracerProviderOptions (tracerProviderOptionsPropagators),
    createTracerProvider,
    getTracerProviderInitializationOptions,
    setGlobalTracerProvider,
    shutdownTracerProvider,
 )
import UnliftIO (bracket)
import UnliftIO.Async (asyncWithUnmask, cancel)
import UnliftIO.Exception (catchAny, tryAny)

import Ecluse.Core.Fault.Http (displayFaultT)
import Ecluse.Runtime.Log (moduleLog)
import Ecluse.Runtime.Telemetry.Batched (batchMeterProvider)
import Ecluse.Runtime.Telemetry.Escape (withEscapeHandler)
import Ecluse.Runtime.Telemetry.ExportFailure (
    ExportFailureSink,
    exportFailureSink,
    installExportErrorHandler,
    observeExportResult,
    observeFlushFault,
 )
import Ecluse.Runtime.Telemetry.Scrape (MetricScrape, metricScrapeFor, withScrapeListener)

import Data.Universe.Class (Universe (..))
import Data.Universe.Generic (universeGeneric)

import Ecluse.Core.Supervision (superviseBackground)
import Ecluse.Core.Wire (WireVocab (..), parseWire)

-- | The @ECLUSE_OBSERVABILITY__TELEMETRY@ master switch. Telemetry is opt-in, so 'TelemetryOff' is the default.
data TelemetrySwitch
    = -- | Telemetry is disabled (the default): nothing is wired and nothing is emitted.
      TelemetryOff
    | -- | Telemetry is enabled: the SDK providers are built from the standard @OTEL_*@ environment and the OTLP exporter is active.
      TelemetryOn
    deriving stock (Eq, Generic, Show)

instance Universe TelemetrySwitch where universe = universeGeneric

-- Listed @on@ before @off@: that is the order the accepted-set message names them.
instance WireVocab TelemetrySwitch where
    wireKind = "telemetry switch"
    wireTable =
        (TelemetryOn, "on")
            :| [(TelemetryOff, "off")]

{- | Parse a 'TelemetrySwitch' from its wire name. An unrecognised value fails loudly with the
accepted set, never falling back to a mode.

>>> parseTelemetrySwitch "off"
Right TelemetryOff

>>> parseTelemetrySwitch "on"
Right TelemetryOn

>>> parseTelemetrySwitch "maybe"
Left "unknown telemetry switch \"maybe\" (expected one of: on, off)"
-}
parseTelemetrySwitch :: Text -> Either Text TelemetrySwitch
parseTelemetrySwitch = parseWire

-- | The telemetry handle held in the composition root: the off-by-default no-op or the enabled providers. The disabled case carries no provider, so telemetry is inert rather than unsampled.
data Telemetry
    = -- | The off-by-default no-op: no providers, nothing emitted.
      TelemetryDisabled
    | -- | The enabled handle carrying the SDK's providers, built from the @OTEL_*@ environment, in a product so no selector is partial.
      TelemetryEnabled TelemetryProviders

-- | The SDK providers an enabled 'Telemetry' handle carries: a total product, so its fields are not partial selectors over the 'Telemetry' sum.
data TelemetryProviders = TelemetryProviders
    { tpTracerProvider :: TracerProvider
    -- ^ The SDK tracer provider the proxy hangs spans on.
    , tpMeterProvider :: MeterProvider
    -- ^ The SDK meter provider the proxy hangs metric instruments on.
    }

-- | The disabled telemetry handle: the off-by-default no-op that holds no providers and emits nothing. This is what an unset @ECLUSE_OBSERVABILITY__TELEMETRY@ resolves to.
telemetryDisabled :: Telemetry
telemetryDisabled = TelemetryDisabled

-- | Build an enabled telemetry handle from the SDK signals 'withTelemetry' brackets.
telemetryEnabled :: OTelSignals -> Telemetry
telemetryEnabled signals =
    TelemetryEnabled
        TelemetryProviders
            { tpTracerProvider = otelTracerProvider signals
            , tpMeterProvider = otelMeterProvider signals
            }

-- | The tracer provider a 'Telemetry' handle exposes, 'Nothing' when telemetry is disabled. 'Nothing' means emit nothing, never fabricate a no-op provider at the edge.
telemetryTracerProvider :: Telemetry -> Maybe TracerProvider
telemetryTracerProvider = \case
    TelemetryDisabled -> Nothing
    TelemetryEnabled providers -> Just (tpTracerProvider providers)

-- | The meter provider a 'Telemetry' handle exposes, 'Nothing' when telemetry is disabled (the dual of 'telemetryTracerProvider' for metric instruments).
telemetryMeterProvider :: Telemetry -> Maybe MeterProvider
telemetryMeterProvider = \case
    TelemetryDisabled -> Nothing
    TelemetryEnabled providers -> Just (tpMeterProvider providers)

-- | Run an action with a 'Telemetry' handle bracketed by the 'TelemetrySwitch'. 'TelemetryOff' opens nothing. 'TelemetryOn' builds the providers, runs the scrape listener, and tears both down.
withTelemetry :: TelemetrySwitch -> LogEnv -> (Telemetry -> IO a) -> IO a
withTelemetry switch logEnv use = case switch of
    TelemetryOff -> use telemetryDisabled
    TelemetryOn -> do
        sink <- exportFailureSink logEnv
        installExportErrorHandler sink
        registerObservedSpanExporter sink
        bracket (initializeObservedOpenTelemetry logEnv sink) (shutdownWithin logEnv shutdownFlushMicros . otelShutdown . fst) $ \(signals, scrape) ->
            withScrapeListener logEnv scrape (use (telemetryEnabled signals))

{- | Wait only this many microseconds for the providers to flush and shut down, then abandon them with a warning.
A bracket's release cannot be interrupted, and http-client ends a silent exchange by interrupting it, so the
shutdown runs on a thread of its own. A collector that accepts a connection and never answers cannot hold the exit.
-}
shutdownWithin :: LogEnv -> Int -> IO () -> IO ()
shutdownWithin logEnv micros shutdown = do
    ended <- newEmptyTMVarIO
    expired <- registerDelay micros
    void (asyncWithUnmask (\unmask -> tryAny (unmask shutdown) >>= atomically . putTMVar ended))
    outcome <- atomically ((Just <$> readTMVar ended) `orElse` (Nothing <$ (readTVar expired >>= check)))
    case outcome of
        Just (Right ()) -> pass
        Just (Left err) -> warn ("telemetry shutdown failed, so its last export may be lost: " <> displayFaultT err)
        Nothing -> warn ("telemetry did not finish its last export within " <> show (micros `div` 1_000_000) <> " seconds of shutdown, so that export is lost")
  where
    warn = moduleLog logEnv "Ecluse.Runtime.Telemetry" WarningS

-- Long enough for a healthy collector, and short enough to fit beside the drain in a termination grace period.
shutdownFlushMicros :: Int
shutdownFlushMicros = 5_000_000

{- Wrap the OTLP span exporter so a failed export is observed: @hs-opentelemetry@ 1.0.0.0
discards the 'ExportResult' in the batch processor, so the failure is otherwise invisible. -}
observeSpanExporter :: ExportFailureSink -> SpanExporter -> SpanExporter
observeSpanExporter sink inner =
    inner
        { spanExporterExport = \completedSpans -> do
            result <- spanExporterExport inner completedSpans
            observeExportResult sink "span" result
            pure result
        }

-- Dual of 'observeSpanExporter' for the periodic metric reader's exporter (which likewise
-- discards the 'ExportResult').
observeMetricExporter :: ExportFailureSink -> MetricExporter -> MetricExporter
observeMetricExporter sink inner =
    inner
        { metricExporterExport = \batches -> do
            result <- metricExporterExport inner batches
            observeExportResult sink "metric" result
            pure result
        }

{- Register the observed OTLP span exporter under the @otlp@ key before the SDK's env-driven
tracer init runs: the registry prefers a registered factory over the built-in default. -}
registerObservedSpanExporter :: ExportFailureSink -> IO ()
registerObservedSpanExporter sink =
    registerSpanExporterFactory
        "otlp"
        (observeSpanExporter sink <$> (otlpExporter =<< loadExporterEnvironmentVariables))

{- Mirror @hs-opentelemetry-sdk@ 1.0.0.0's @initializeOpenTelemetry@. The tracer reads the
registry, so 'registerObservedSpanExporter' runs first. Re-diff against the SDK on a bump. -}
initializeObservedOpenTelemetry :: LogEnv -> ExportFailureSink -> IO (OTelSignals, Maybe MetricScrape)
initializeObservedOpenTelemetry logEnv sink =
    initializeObservedOpenTelemetryWith (initializeObservedMeterProvider logEnv sink) initializeGlobalLoggerProvider

-- | Release acquired providers if a later provider fails to initialise.
initializeObservedOpenTelemetryWith :: IO (MeterProvider, Maybe MetricScrape) -> IO LoggerProvider -> IO (OTelSignals, Maybe MetricScrape)
initializeObservedOpenTelemetryWith acquireMeter acquireLogger =
    Exception.bracketOnError initializeEscapeHandledTracerProvider (\provider -> void (shutdownTracerProvider provider Nothing)) $ \tracerProvider ->
        Exception.bracketOnError acquireMeter (\(provider, _) -> void (shutdownMeterProvider provider Nothing)) $ \(meterProvider, scrape) ->
            Exception.bracketOnError acquireLogger (\provider -> void (shutdownLoggerProvider provider Nothing)) $ \loggerProvider -> do
                let shutdown = do
                        void (shutdownTracerProvider tracerProvider Nothing) `catchAny` const pass
                        void (shutdownMeterProvider meterProvider Nothing) `catchAny` const pass
                        void (shutdownLoggerProvider loggerProvider Nothing) `catchAny` const pass
                pure
                    ( OTelSignals
                        { otelTracerProvider = tracerProvider
                        , otelMeterProvider = meterProvider
                        , otelLoggerProvider = loggerProvider
                        , otelPropagators = mempty
                        , otelShutdown = shutdown
                        }
                    , scrape
                    )

{- Mirror @hs-opentelemetry-sdk@ 1.0.0.0's @initializeGlobalTracerProvider@, adding 'withEscapeHandler'
so an escaping exception never puts a request on a span. Re-diff against the SDK on a bump. -}
initializeEscapeHandledTracerProvider :: IO TracerProvider
initializeEscapeHandledTracerProvider = do
    (processors, options) <- getTracerProviderInitializationOptions
    setGlobalTextMapPropagator (tracerProviderOptionsPropagators options)
    provider <- createTracerProvider processors (withEscapeHandler options)
    setGlobalTracerProvider provider
    pure provider

{- Mirror @hs-opentelemetry-sdk@ 1.0.0.0's @initializeGlobalMeterProvider@, batching synchronous
records, observing the exporter's failures, and lifting the meter environment out for the scrape. -}
initializeObservedMeterProvider :: LogEnv -> ExportFailureSink -> IO (MeterProvider, Maybe MetricScrape)
initializeObservedMeterProvider logEnv sink = do
    disabled <- lookupBooleanEnv "OTEL_SDK_DISABLED"
    if disabled
        then (noopMeterProvider, Nothing) <$ setGlobalMeterProvider noopMeterProvider
        else do
            exporter <- observeMetricExporter sink <$> resolveMetricExporter
            readerOptions <- periodicMetricReaderOptionsFromEnv
            builtInResources <- detectBuiltInResources
            envResources <- mkResource . map Just <$> detectResourceAttributes
            let resources = materializeResources (mergeResources envResources builtInResources)
            Exception.bracketOnError (createMeterProvider resources defaultSdkMeterProviderOptions) (\(provider, _) -> void (shutdownMeterProvider provider Nothing)) $ \(sdkProvider, env) -> do
                (batched, flushStep) <- batchMeterProvider (observeFlushFault sink) sdkProvider
                initializeMeterWorkers logEnv flushStep (forkPeriodicMetricReader env exporter readerOptions) $ \stop -> do
                    let provider = beforeShutdown stop batched
                    setGlobalMeterProvider provider
                    scrape <- metricScrapeFor env
                    pure (provider, scrape)

-- | Release the reader and flusher if final setup fails. The supplied stop always attempts both.
initializeMeterWorkers :: LogEnv -> IO () -> IO PeriodicMetricReaderHandle -> (IO () -> IO a) -> IO a
initializeMeterWorkers logEnv flushStep acquireReader use = Exception.mask $ \restore -> do
    readerHandle <- acquireReader
    -- Acquisition is masked. The flusher must remain cancellable.
    flusher <-
        asyncWithUnmask (\unmask -> unmask (superviseBackground "metric-flush" logEnv flushStep))
            `Exception.onException` (stopPeriodicMetricReader readerHandle `catchAny` const pass)
    let stop = stopPeriodicMetricReader readerHandle `Exception.finally` cancel flusher
    restore (use stop) `Exception.onException` (stop `catchAny` const pass)

{- Run a stop before the provider shuts down: the reader's, whose final export is the last, then the
flusher's. The order mirrors the SDK's own, so it is part of the same version-pin re-diff surface. -}
beforeShutdown :: IO () -> MeterProvider -> MeterProvider
beforeShutdown stop provider =
    provider{meterProviderShutdown = \timeout -> stop >> meterProviderShutdown provider timeout}
