-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

-- | Keep automatic discovery while refusing a run that skipped an example.
module SpecHook (hook) where

import Test.Hspec (Spec)

import Ecluse.Test.Contract.UnitReport (everyExampleRuns)

hook :: Spec -> Spec
hook = everyExampleRuns
