-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

-- | A fast supervision policy, and a bounded supervised run, for specs that drive supervision.
module Ecluse.Test.Supervision (
    fastPolicy,
    superviseBriefly,
) where

import Katip (KatipContext)
import UnliftIO (MonadUnliftIO, timeout)
import UnliftIO.Exception (throwIO, tryAny)

import Ecluse.Core.Supervision (
    BackoffSchedule (BackoffSchedule, bsBaseMicros, bsCapMicros),
    FaultDisposition,
    SupervisionPolicy (SupervisionPolicy, spBackoff, spClassify, spLabel),
 )
import Ecluse.Core.Supervision.Internal (superviseLoopWithDelay)

-- | A policy over the given classifier with a tiny backoff, so a test never sleeps long.
fastPolicy :: (SomeException -> FaultDisposition) -> SupervisionPolicy
fastPolicy classify =
    SupervisionPolicy
        { spLabel = "test-loop"
        , spClassify = classify
        , spBackoff = BackoffSchedule{bsBaseMicros = 1_000, bsCapMicros = 8_000}
        }

{- | Run @step@ under 'fastPolicy', classing its fault as @disposition@, until the loop logs that
fault. A permanent fault fails up after its line, and a transient one stops at the backoff that
follows its line, so a slow step never cuts the line off. Ten seconds bound a step that never
faults.
-}
superviseBriefly :: (MonadUnliftIO m, KatipContext m) => FaultDisposition -> m a -> m ()
superviseBriefly disposition step =
    void . timeout 10_000_000 . tryAny $
        superviseLoopWithDelay (const (throwIO FirstFaultLogged)) (fastPolicy (const disposition)) (void step)

-- Thrown by the backoff that follows the first logged fault, so a brief run ends instead of sleeping.
data FirstFaultLogged = FirstFaultLogged
    deriving stock (Show)

instance Exception FirstFaultLogged
