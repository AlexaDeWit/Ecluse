-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
-- SPDX-License-Identifier: MIT

-- | The one exchange that reads a Compact Index directory, whichever records its caller keeps.
module Ecluse.Core.Registry.RubyGems.Directory.Fetch (fetchDirectoryWith) where

import Network.HTTP.Client (brRead, responseBody, responseHeaders, responseStatus)
import Network.HTTP.Types (statusCode)

import Ecluse.Core.Credential (ClientCredential)
import Ecluse.Core.Fault.RetryAfter (responseRetryAfter)
import Ecluse.Core.Registry (BodyOutcome (SuccessBody, UnreadStatus), FetchFault (FetchUrlUnformable))
import Ecluse.Core.Registry.Exchange (formThen, runExchangeUsing)
import Ecluse.Core.Registry.Exchange.Types (ExchangeClient)
import Ecluse.Core.Registry.JsonStream (Steps, StreamResult (streamValue), readStepsWithEnd)
import Ecluse.Core.Registry.Metadata (MetadataError (MetadataUndecodable), metadataResponse)
import Ecluse.Core.Registry.Metadata.RecordStream (finishRecordSteps)
import Ecluse.Core.Registry.Public (ReadControl)
import Ecluse.Core.Registry.Request (BaseRequest, sealRequest)
import Ecluse.Core.Registry.RubyGems.Request (gemDirectoryRequestUnder)
import Ecluse.Core.Security (BodyLimit (MetadataBodyLimit), Limits (..))
import Ecluse.Core.Telemetry.Span (TracingPort (spanDirectoryDecode, spanDirectoryFetch))

-- | Read a directory's records to its end under the metadata byte bound, inside the directory spans.
fetchDirectoryWith :: TracingPort -> ReadControl -> ExchangeClient -> Limits -> BaseRequest -> Maybe ClientCredential -> Steps IO a -> IO (Either MetadataError a)
fetchDirectoryWith tracing control client limits base credential steps =
    (first (const MetadataUndecodable) . streamValue <=< metadataResponse)
        <$> spanDirectoryFetch
            tracing
            ( formThen
                FetchUrlUnformable
                ( \upstream -> runExchangeUsing control client (progressFloor limits) upstream $ \response ->
                    if statusCode (responseStatus response) == 200
                        then fmap (SuccessBody 200) <$> spanDirectoryDecode tracing (readStepsWithEnd id finishRecordSteps (MetadataBodyLimit (maxMetadataBytes limits)) steps (brRead (responseBody response)))
                        else Right . UnreadStatus (statusCode (responseStatus response)) <$> responseRetryAfter (responseHeaders response)
                )
                (sealRequest <$> gemDirectoryRequestUnder base credential)
            )
