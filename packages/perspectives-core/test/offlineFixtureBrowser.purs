-- SPDX-FileCopyrightText: 2026 Joop Ringelberg, Cor Baars
-- SPDX-License-Identifier: GPL-3.0-or-later

module Test.OfflineFixtureBrowser where

import Prelude

import Control.Monad.Error.Class (throwError)
import Control.Promise (Promise, fromAff)
import Data.Array (length)
import Data.Foldable (for_)
import Effect (Effect)
import Effect.Exception (error)
import Perspectives.InstanceRepresentation (PerspectRol(..))
import Perspectives.ModelBundle (readModelBundle)
import Perspectives.Persistence.API (getDocumentAtRevision, getDocument_)
import Perspectives.RunPerspectives (runPerspectivesWithoutCouchdb)

type Fixture = { id :: String, revision :: String }

validate :: Array Fixture -> Array Fixture -> Effect (Promise { models :: Int, manifests :: Int })
validate models manifests = fromAff $ runPerspectivesWithoutCouchdb "offline-fixture-diagnostic" do
  for_ models \fixture -> do
    bundle <- readModelBundle "https://perspectives.domains/models_perspectives_domains" fixture.id
    unless (bundle.revision == fixture.revision)
      $ throwError
      $ error ("Unexpected revision: " <> fixture.id)
  for_ manifests \fixture -> do
    PerspectRol _ <- getDocument_ "https://perspectives.domains/cw_perspectives_domains" fixture.id
    PerspectRol _ <- getDocumentAtRevision "https://perspectives.domains/cw_perspectives_domains" fixture.id fixture.revision
    pure unit
  pure { models: length models, manifests: length manifests }
