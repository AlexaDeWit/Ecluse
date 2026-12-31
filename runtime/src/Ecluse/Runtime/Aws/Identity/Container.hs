-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

{- | The role that EKS Pod Identity gives a pod, asked for at @AWS_CONTAINER_CREDENTIALS_FULL_URI@. @amazonka@ reads
only the relative address that ECS sets.

The request carries the pod's own token, and the answer carries the role's credentials. So plain HTTP goes only to the
addresses AWS's own SDKs accept, all of them on the host itself, and never through a proxy.
-}
module Ecluse.Runtime.Aws.Identity.Container (
    fromContainerFullUriEnv,
) where

import Ecluse.Runtime.Aws.Identity.Container.Internal (fromContainerFullUriEnv)
