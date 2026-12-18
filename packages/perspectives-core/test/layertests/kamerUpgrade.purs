-- SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
-- SPDX-License-Identifier: GPL-3.0-or-later

module Test.KamerUpgrade (main, theSuite) where

import Prelude

import Control.Monad.Error.Class (try)
import Data.Array (concatMap, elem, fromFoldable, sort)
import Data.Either (Either(..))
import Data.Foldable (all, any, for_)
import Data.Maybe (Maybe(..))
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Decacheable (decache)
import Effect (Effect)
import Effect.Aff.Class (liftAff)
import Node.Encoding (Encoding(..))
import Node.FS.Aff (readTextFile)
import Perspectives.ContextAndRole (defaultContextRecord)
import Perspectives.Data.EncodableMap as EM
import Perspectives.DataUpgrade (addKamerNotificationAspect, stadskamersSortedRoleTypes)
import Perspectives.DomeinCache (storeDomeinFileInCache)
import Perspectives.DomeinFile (DomeinFile(..), defaultDomeinFileRecord)
import Perspectives.Extern.Couchdb (contextInstancesOfType)
import Perspectives.Identifiers (unversionedModelUri)
import Perspectives.InstanceRepresentation (PerspectContext(..))
import Perspectives.Parsing.Arc (domain)
import Perspectives.Parsing.Arc.AST (ContextE(..), ContextPart(..), RoleE(..), RolePart(..))
import Perspectives.Parsing.Arc.IndentParser (runIndentParser)
import Perspectives.Persistent (entitiesDatabaseName, forceSaveContext, getPerspectContext, saveEntiteit_)
import Perspectives.PerspectivesState (setModelUri)
import Perspectives.Representation.Class.Cacheable (cacheEntity)
import Perspectives.Representation.InstanceIdentifiers (ContextInstance(..))
import Perspectives.Representation.TypeIdentifiers (ContextType(..), EnumeratedRoleType(..))
import Perspectives.ResourceIdentifiers (createDefaultIdentifier)
import Perspectives.RunPerspectives (runPerspectivesWithoutCouchdb)
import Perspectives.SetupCouchdb (setContextView)
import Perspectives.SideCar.PhantomTypedNewtypes (ModelUri(..))
import Test.Unit (TestSuite, suite, test)
import Test.Unit.Assert (assert, equal)
import Test.Unit.Main (runTest)

main :: Effect Unit
main = runTest theSuite

theSuite :: TestSuite
theSuite = suite "Kamer notification aspect upgrade" do
  test "the SortedRole upgrade targets the qualified roles declared in Stadskamers" do
    source <- readTextFile UTF8 "src/model/variousmodels/stadskamers@7.0.arc"
    parsed <- runIndentParser source domain
    case parsed of
      Left err -> assert ("Could not parse Stadskamers: " <> show err) false
      Right root@(ContextE { id }) ->
        equal (sort $ sortedRoles (unversionedModelUri id) root) (sort stadskamersSortedRoleTypes)

  test "updates persisted and cached instances once using stable types" do
    runPerspectivesWithoutCouchdb "kamer-upgrade" do
      db <- entitiesDatabaseName
      setContextView db
      let
        model = ModelUri "model://joopringelberg.nl#Stadskamers"
        stableModel = ModelUri "model://joopringelberg.nl#stablemodel"
        system = ModelUri "model://perspectives.domains#System"
        stableSystem = ModelUri "model://perspectives.domains#stablesystem"
        kamer = ContextType "model://joopringelberg.nl#Stadskamers$Kamer"
        stableKamer = ContextType "model://joopringelberg.nl#stablemodel$stablekamer"
        notification = ContextType "model://perspectives.domains#System$ContextWithNotification"
        stableNotification = ContextType "model://perspectives.domains#stablesystem$stablenotification"
        other = ContextType "model://joopringelberg.nl#stablemodel$other"
        contextId name = ContextInstance $ createDefaultIdentifier name
        stored = contextId "kamer-stored"
        cached = contextId "kamer-cached"
        already = contextId "kamer-already"
        pending = contextId "kamer-pending"
        unrelated = contextId "unrelated"
        context name t types = PerspectContext defaultContextRecord
          { _id = name, id = contextId name, pspType = t, allTypes = types }
      setModelUri model stableModel
      setModelUri system stableSystem
      void $ storeDomeinFileInCache stableModel $ DomeinFile defaultDomeinFileRecord
        { id = stableModel, namespace = model, toStableContextType = EM.fromFoldable [ Tuple kamer stableKamer ] }
      void $ storeDomeinFileInCache stableSystem $ DomeinFile defaultDomeinFileRecord
        { id = stableSystem, namespace = system, toStableContextType = EM.fromFoldable [ Tuple notification stableNotification ] }
      for_
        [ Tuple stored (context "kamer-stored" stableKamer [ stableKamer ])
        , Tuple already (context "kamer-already" stableKamer [ stableKamer, stableNotification ])
        , Tuple unrelated (context "unrelated" other [ other ])
        ]
        \(Tuple id instance_) -> void (saveEntiteit_ id instance_) *> forceSaveContext id
      void $ cacheEntity cached (context "kamer-cached" stableKamer [ stableKamer ])
      void $ saveEntiteit_ pending (context "kamer-pending" stableKamer [ stableKamer, stableNotification ])
      decache stored
      addKamerNotificationAspect
      for_ [ stored, cached, already, pending, unrelated ] decache
      for_ [ stored, cached, already, pending ] \id -> do
        result <- getPerspectContext id
        liftAff $ equal [ stableKamer, stableNotification ] (unwrap result).allTypes
      unchanged <- getPerspectContext unrelated
      liftAff $ equal [ other ] (unwrap unchanged).allTypes
      byAspect <- contextInstancesOfType stableNotification
      liftAff $ assert "The context view must index all upgraded instances" $
        all (flip elem byAspect) [ stored, cached, already, pending ] && not (elem unrelated byAspect)
      before <- getPerspectContext stored
      addKamerNotificationAspect
      after <- getPerspectContext stored
      liftAff $ equal (unwrap before)._rev (unwrap after)._rev

  test "skips an absent model but fails if an installed model lacks its type mapping" do
    runPerspectivesWithoutCouchdb "kamer-upgrade-missing" do
      addKamerNotificationAspect
      let
        model = ModelUri "model://joopringelberg.nl#Stadskamers"
        stableModel = ModelUri "model://joopringelberg.nl#stablemodel"
        system = ModelUri "model://perspectives.domains#System"
        stableSystem = ModelUri "model://perspectives.domains#stablesystem"
      setModelUri model stableModel
      setModelUri system stableSystem
      void $ storeDomeinFileInCache stableModel $ DomeinFile defaultDomeinFileRecord { id = stableModel, namespace = model }
      void $ storeDomeinFileInCache stableSystem $ DomeinFile defaultDomeinFileRecord { id = stableSystem, namespace = system }
      result <- try addKamerNotificationAspect
      liftAff $ assert "A missing stable type mapping must fail the upgrade" case result of
        Left _ -> true
        Right _ -> false
      let
        kamer = ContextType "model://joopringelberg.nl#Stadskamers$Kamer"
        stableKamer = ContextType "model://joopringelberg.nl#stablemodel$stablekamer"
      void $ storeDomeinFileInCache stableModel $ DomeinFile defaultDomeinFileRecord
        { id = stableModel, namespace = model, toStableContextType = EM.fromFoldable [ Tuple kamer stableKamer ] }
      missingNotification <- try addKamerNotificationAspect
      liftAff $ assert "A missing notification type mapping must fail the upgrade" case missingNotification of
        Left _ -> true
        Right _ -> false

sortedRoles :: String -> ContextE -> Array EnumeratedRoleType
sortedRoles namespace (ContextE { contextParts }) = concatMap collect (fromFoldable contextParts)
  where
  collect (CE nested@(ContextE { id })) = sortedRoles (namespace <> "$" <> id) nested
  collect (RE (RoleE { id, roleParts }))
    | any isSortedRole roleParts = [ EnumeratedRoleType (namespace <> "$" <> id) ]
  collect _ = []

  isSortedRole (RoleAspect "sys:SortedRole" _ _) = true
  isSortedRole _ = false
