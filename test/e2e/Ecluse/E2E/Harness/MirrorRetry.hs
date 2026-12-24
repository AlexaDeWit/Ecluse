-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

-- | How long a case waits for a mirror job that SQS must first hand out again.
module Ecluse.E2E.Harness.MirrorRetry (mirrorRetryAttempts) where

import Ecluse.Core.Clock (secondsToMicros)
import Ecluse.Core.Queue (Seconds (Seconds))
import Ecluse.E2E.Harness.Container (containerLogPollMicros)
import Ecluse.Runtime.Queue.Sqs.Internal (SqsConfig (sqsVisibilityTimeout, sqsWaitSeconds), defaultSqsConfig)

-- | A failed visibility reset can keep a retry hidden until its original queue lease expires.
mirrorRetryAttempts :: Text -> Int
mirrorRetryAttempts queue = 120 + secondsToMicros (fromIntegral (visibilitySeconds + sqsWaitSeconds config)) `div` containerLogPollMicros
  where
    config = defaultSqsConfig queue "us-east-1"
    Seconds visibilitySeconds = sqsVisibilityTimeout config
