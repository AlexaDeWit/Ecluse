-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

{- | A marker in the measured proxy's eventlog, which @scripts/eventlog-summary.sh@ reads to find the
measured window. The RTS drops a marker when the process writes no eventlog.

The lint rules ban @Debug.Trace@ to keep debugging output out of committed code. This module is their
one exception, because the marker is a measurement the harness depends on.
-}
module Ecluse.BenchLoad.EventlogMarker (markEventlog) where

import Debug.Trace (traceMarkerIO)

-- | Place a marker with this label in the eventlog.
markEventlog :: Text -> IO ()
markEventlog = traceMarkerIO . toString
