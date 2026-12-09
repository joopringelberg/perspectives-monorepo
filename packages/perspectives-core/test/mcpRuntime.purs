-- SPDX-FileCopyrightText: 2026 Joop Ringelberg
-- SPDX-License-Identifier: GPL-3.0-or-later

module Tools.McpRuntime (main, start, send, stop) where

import Prelude

import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Aff (runAff_)
import Effect.Exception (message)
import Perspectives.Lsp.Server (handleLspMessage)
import Perspectives.PerspectivesState (defaultRuntimeOptions)
import Test.PDRInstance (noBus, startPDRInstance, testPouchdbUser)
import Test.PDRInstance.Types (PDRInstance, runInPDR)

main :: Effect Unit
main = pure unit

start :: (String -> Effect Unit) -> (PDRInstance -> Effect Unit) -> Effect Unit
start onError onSuccess = runAff_ (either (onError <<< message) onSuccess) $
  startPDRInstance (testPouchdbUser "mcp") defaultRuntimeOptions Nothing noBus

send :: PDRInstance -> String -> (String -> Effect Unit) -> (Array String -> Effect Unit) -> Effect Unit
send pdr request onError onSuccess = runAff_ (either (onError <<< message) onSuccess) $
  runInPDR pdr (handleLspMessage request)

stop :: PDRInstance -> (String -> Effect Unit) -> (Unit -> Effect Unit) -> Effect Unit
stop pdr onError onSuccess = runAff_ (either (onError <<< message) onSuccess) pdr.shutdown
