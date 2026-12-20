-- BEGIN LICENSE
-- Perspectives Distributed Runtime
-- SPDX-FileCopyrightText: 2019 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
-- SPDX-License-Identifier: GPL-3.0-or-later
--
-- This program is free software: you can redistribute it and/or modify
-- it under the terms of the GNU General Public License as published by
-- the Free Software Foundation, either version 3 of the License, or
-- (at your option) any later version.
--
-- This program is distributed in the hope that it will be useful,
-- but WITHOUT ANY WARRANTY; without even the implied warranty of
-- MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
-- GNU General Public License for more details.
--
-- You should have received a copy of the GNU General Public License
-- along with this program.  If not, see <https://www.gnu.org/licenses/>.
--
-- Full text of this license can be found in the LICENSE directory in the projects root.

-- END LICENSE

-- | The PDR doubles as a Language Server (LSP) for ARC.
-- | Messages arrive through the API (request type `Lsp`, the JSON-RPC message as `subject`)
-- | and every call returns the (possibly empty) list of JSON-RPC messages the server emits in reaction:
-- | a response for requests, and notifications such as `textDocument/publishDiagnostics`.
-- |
-- | Analysis is sterile: the source is parsed and compiled (phases one to three plus the type checker),
-- | but nothing is normalised to stable identifiers, cached or stored.
-- | Synchronisation is full-document only (no incremental parsing yet). Results of an analysis
-- | of a document version that has been superseded in the meantime are discarded.
module Perspectives.Lsp.Server
  ( handleLspMessage
  , modelSourceScheme
  , roleProperties
  , isOnlookerReceiver
  , resolveRepositoryIdentityReport
  ) where

import Prelude

import Control.Monad.Error.Class (catchError, throwError)
import Control.Monad.State (modify)
import Control.Monad.Trans.Class (lift)
import Data.Array (all, any, catMaybes, concat, delete, elem, filter, filterA, find, foldl, head, last, length, null, snoc, uncons, (!!))
import Data.Either (Either(..), hush)
import Data.Foldable (for_)
import Data.Traversable (for, traverse)
import Data.List (List(..))
import Data.Array (fromFoldable)
import Data.Map (lookup) as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Newtype (over, unwrap)
import Data.Nullable (Nullable, notNull, null) as N
import Data.String (Pattern(..), split, stripPrefix)
import Data.String (length) as String
import Data.Tuple (Tuple(..))
import Effect.Aff.Class (liftAff)
import Effect.Class (liftEffect)
import Effect.Exception (error, message) as Exception
import Effect.Ref (Ref, modify_, new)
import Effect.Ref (read) as Ref
import Effect.Unsafe (unsafePerformEffect)
import Foreign (Foreign)
import Foreign.Object (Object, empty, insert, toUnfoldable)
import Foreign.Object (delete, lookup) as OBJ
import Partial.Unsafe (unsafePartial)
import Perspectives.Checking.PerspectivesTypeChecker (checkDomeinFile)
import Perspectives.CoreTypes (MonadPerspectives, (##=), (##>), (##>>))
import Perspectives.Data.EncodableMap (EncodableMap)
import Perspectives.Data.EncodableMap (lookup, values) as EM
import Perspectives.DomeinCache (retrieveDomeinFile)
import Perspectives.DomeinFile (DomeinFile(..), DomeinFileRecord, defaultDomeinFileRecord)
import Perspectives.Identifiers (isModelUri, modelUri2ModelUrl, modelUriVersion, typeUri2ModelUri, unversionedModelUri)
import Perspectives.Lsp.Diagnostics (Diagnostic, LspRange, arcPosition2LspPosition, error2Diagnostic, originFilterWarning2Diagnostic, provenanceWarning2Diagnostic, warning2Diagnostic)
import Perspectives.Lsp.Resolve (Definition, Resolution(..), enclosingScope, indexedDeclaration, localName, nameAt, propertyListObjectAt, references, resolve, selectionRange)
import Perspectives.Parsing.Arc (domain)
import Perspectives.Parsing.Arc.AST (ContextE(..))
import Perspectives.Parsing.Arc.IndentParser (runIndentParser, runIndentParserWithIdentityAnnotations)
import Perspectives.Parsing.Arc.PhaseThree (phaseThree)
import Perspectives.Parsing.Arc.PhaseThree.CheckPerspectivesModifiers (originFilterWarnings)
import Perspectives.Parsing.Arc.PhaseTwo (traverseDomain)
import Perspectives.Parsing.Arc.PhaseTwoDefs (runPhaseTwo_', toStableModelUri, withDomeinFile)
import Perspectives.Parsing.Arc.CheckSynchronization (propertyProvenanceWarnings)
import Perspectives.Error.Pretty (humanizePerspectivesWarning, renderMultiplePerspectivesErrors)
import Perspectives.ModelDependencies (onlookers)
import Perspectives.ModelDependencies (modelURIReadable, versionedModelManifestModelCuid, versionedModelURI) as MD
import Perspectives.Parsing.Arc.Position (ArcPosition(..))
import Perspectives.Parsing.Messages (PerspectivesError(..))
import Perspectives.Persistence.API (fromBlob, getAttachment)
import Perspectives.ModelBundle (readModelBundle)
import Perspectives.Persistent (modelDatabaseName)
import Perspectives.Query.QueryTypes (Calculation(..), Domain(..), RoleInContext(..), range)
import Perspectives.Query.UnsafeCompiler (getPropertyValues, getRoleInstances)
import Perspectives.Representation.ExplicitSet (ExplicitSet(..))
import Perspectives.Representation.Perspective (Perspective(..), PropertyVerbs(..))
import Perspectives.Representation.CalculatedRole (CalculatedRole(..))
import Perspectives.Representation.ADT (ADT(..))
import Perspectives.Representation.Class.PersistentType (getCalculatedProperty, getCalculatedRole, getContext, getEnumeratedProperty, getEnumeratedRole)
import Perspectives.Representation.Context (Context(..))
import Perspectives.Representation.EnumeratedRole (EnumeratedRole(..))
import Perspectives.Representation.InstanceIdentifiers (RoleInstance(..), Value(..))
import Perspectives.PerspectivesState (getWarnings, resetWarnings, setWarnings)
import Perspectives.Representation.TypeIdentifiers (CalculatedPropertyType(..), CalculatedRoleType(..), ContextType(..), EnumeratedPropertyType(..), EnumeratedRoleType(..), PropertyType(..), RoleType(..), ViewType(..), propertytype2string, roletype2string)
import Perspectives.SideCar.PhantomTypedNewtypes (Readable)
import Perspectives.Sidecar.NormalizeTypeNames (StableIdMappingForModel, getinstalledModelCuids)
import Perspectives.Sidecar.IdentityChanges (IdentityReport, bundledRevision)
import Perspectives.Sidecar.ToReadable (toReadable)
import Perspectives.Sidecar.StableIdMapping (ModelUri(..), Stable, fromLocalModels)
import Perspectives.Sidecar.ToStable as Sidecar
import Perspectives.Instances.ObjectGetters (binding, context)
import Perspectives.RunMonadPerspectivesTransaction (runSterileTransaction)
import Perspectives.TypePersistence.LoadArc (loadAndCompileArcFile_, normalizeTrailingWhitespace, parseError2PerspectivesError)
import Perspectives.TCP.Configuration (bindingEqualsOrSpecialisesOnlookers, toOnlookerCR)
import Perspectives.Warning (provenanceReceivers)
import Simple.JSON (class ReadForeign, class WriteForeign, read, readJSON, readJSON_, writeJSON)

-----------------------------------------------------------
-- DOCUMENT STORE
-----------------------------------------------------------
type Analysis =
  { definitions :: Array Definition
  , namespaces :: Object String
  , contexts :: Object Context
  , enumeratedRoles :: Object EnumeratedRole
  , calculatedRoles :: Object CalculatedRole
  -- The (expanded) names given with `indexed`, positioned at the context or role that declares them.
  , indexedNames :: Array Definition
  , provenanceDiagnostics :: Array Diagnostic
  }

type Document = { text :: String, version :: Int, analysis :: Maybe Analysis, analysisText :: Maybe String }

-- | Open documents, by URI. There is one PDR per worker, so a module-level store suffices.
documents :: Ref (Object Document)
documents = unsafePerformEffect (new empty)

-- | Uri scheme for the (read-only) sources of installed models, e.g. `perspectives-model:model://perspectives.domains#System`.
modelSourceScheme :: String
modelSourceScheme = "perspectives-model:"

-----------------------------------------------------------
-- JSON-RPC
-----------------------------------------------------------
type Incoming = { method :: Maybe String, id :: Maybe Foreign, params :: Maybe Foreign }

type Position = { line :: Int, character :: Int }
type Location = { uri :: String, range :: LspRange }

respond :: forall a. WriteForeign a => Foreign -> a -> String
respond id result = writeJSON { jsonrpc: "2.0", id, result }

respondError :: Foreign -> Int -> String -> String
respondError id code message = writeJSON { jsonrpc: "2.0", id, error: { code, message } }

publishDiagnostics :: String -> Int -> Array Diagnostic -> String
publishDiagnostics uri version diagnostics = writeJSON
  { jsonrpc: "2.0", method: "textDocument/publishDiagnostics", params: { uri, version, diagnostics } }

params' :: forall a. ReadForeign a => Maybe Foreign -> Maybe a
params' mp = mp >>= hush <<< read

-- Older reports already contain their historical revision; only bundled reports
-- resolve their revision from the verified document containing the attachment.
resolveRepositoryIdentityReport :: String -> String -> String -> Either String String
resolveRepositoryIdentityReport revision arc text = case readJSON text of
  Left problem -> Left ("Invalid identity report: " <> show problem)
  Right (report :: IdentityReport)
    | report.revision /= bundledRevision -> Right text
    | normalizeTrailingWhitespace report.source /= arc -> Left "Identity report source does not match the stored model."
    | otherwise -> Right $ writeJSON (report { revision = revision })

-- | Handle a single JSON-RPC message. Returns the messages to send back to the client.
handleLspMessage :: String -> MonadPerspectives (Array String)
handleLspMessage message = case readJSON_ message :: Maybe Incoming of
  Nothing -> pure []
  Just { method, id: mid, params } -> case method, mid of
    Just "initialize", Just id -> pure
      [ respond id
          { capabilities: { textDocumentSync: 1, definitionProvider: true, referencesProvider: true, completionProvider: { triggerCharacters: [ "(", "," ] } }
          , serverInfo: { name: "perspectives-pdr" }
          }
      ]
    Just "shutdown", Just id -> pure [ respond id (N.null :: N.Nullable Int) ]
    Just "textDocument/didOpen", _ -> case params' params of
      Just ({ textDocument: { uri, text, version } } :: { textDocument :: { uri :: String, text :: String, version :: Int } }) ->
        updateAndAnalyse uri text version
      Nothing -> pure []
    Just "textDocument/didChange", _ -> case params' params of
      Just ({ textDocument: { uri, version }, contentChanges } :: { textDocument :: { uri :: String, version :: Int }, contentChanges :: Array { text :: String } }) ->
        case last contentChanges of
          Just { text } -> updateAndAnalyse uri text version
          Nothing -> pure []
      Nothing -> pure []
    Just "textDocument/didClose", _ -> case params' params of
      Just ({ textDocument: { uri } } :: { textDocument :: { uri :: String } }) -> do
        liftEffect $ modify_ (OBJ.delete uri) documents
        pure [ writeJSON { jsonrpc: "2.0", method: "textDocument/publishDiagnostics", params: { uri, diagnostics: ([] :: Array Diagnostic) } } ]
      Nothing -> pure []
    Just "textDocument/definition", Just id -> case params' params of
      Just ({ textDocument: { uri }, position } :: { textDocument :: { uri :: String }, position :: Position }) -> do
        locations <- catchError (definition uri position) (\_ -> pure [])
        pure [ respond id (if null locations then N.null else N.notNull locations) ]
      Nothing -> pure [ respondError id (-32602) "Invalid params" ]
    Just "textDocument/references", Just id -> case params' params of
      Just ({ textDocument: { uri }, position } :: { textDocument :: { uri :: String }, position :: Position }) -> do
        locations <- catchError (referencesAt uri position) (\_ -> pure [])
        pure [ respond id locations ]
      Nothing -> pure [ respondError id (-32602) "Invalid params" ]
    Just "textDocument/completion", Just id -> case params' params of
      Just ({ textDocument: { uri }, position } :: { textDocument :: { uri :: String }, position :: Position }) -> do
        items <- catchError (completion uri position) (\_ -> pure [])
        pure [ respond id { isIncomplete: false, items } ]
      Nothing -> pure [ respondError id (-32602) "Invalid params" ]
    Just "perspectives/members", Just id -> case params' params of
      Just ({ textDocument: { uri }, position } :: { textDocument :: { uri :: String }, position :: Position }) -> do
        mms <- catchError (members uri position) (\_ -> pure Nothing)
        pure [ respond id (maybe N.null N.notNull mms) ]
      Nothing -> pure [ respondError id (-32602) "Invalid params" ]
    Just "perspectives/perspectivesOn", Just id -> case params' params of
      Just ({ textDocument: { uri }, position } :: { textDocument :: { uri :: String }, position :: Position }) -> do
        mr <- catchError (perspectivesOn uri position) (\_ -> pure Nothing)
        pure [ respond id (maybe N.null N.notNull mr) ]
      Nothing -> pure [ respondError id (-32602) "Invalid params" ]
    Just "perspectives/modelSource", Just id -> case params' params of
      Just ({ uri } :: { uri :: String }) -> do
        msrc <- catchError (modelSource uri) (\_ -> pure Nothing)
        pure [ respond id (maybe N.null (\text -> N.notNull { text }) msrc) ]
      Nothing -> pure [ respondError id (-32602) "Invalid params" ]
    Just "perspectives/identityChanges", Just id -> case params' params of
      Just ({ modelUri, store } :: { modelUri :: String, store :: String })
        | isModelUri modelUri && isJust (modelUriVersion modelUri) && length (split (Pattern ".") (fromMaybe "" (head (split (Pattern "#") modelUri)))) >= 2 && (store == "Repository" || store == "Locally") ->
            catchError
              ( do
                  let split = unsafePartial $ modelUri2ModelUrl (if store == "Locally" then unversionedModelUri modelUri else modelUri)
                  database <- if store == "Locally" then modelDatabaseName else pure split.repositoryUrl
                  report <-
                    if store == "Locally" then do
                      blob <- getAttachment database split.documentName "identityChanges.json"
                      traverse (liftAff <<< fromBlob) blob
                    else do
                      bundle <- readModelBundle database split.documentName
                      let
                        body = case OBJ.lookup "identityChanges.json" bundle.attachments of
                          Nothing -> Nothing
                          Just (Tuple _ attachment) -> attachment
                      traverse
                        ( \blob -> do
                            text <- liftAff $ fromBlob blob
                            case resolveRepositoryIdentityReport bundle.revision (unwrap bundle.model).arc text of
                              Left problem -> throwError $ Exception.error problem
                              Right resolved -> pure resolved
                        )
                        body
                  pure [ respond id (maybe N.null N.notNull report) ]
              )
              (\e -> pure [ respondError id (-32603) ("Cannot read identity report: " <> Exception.message e) ])
      _ -> pure [ respondError id (-32602) "Invalid model URI or storage destination" ]
    Just "perspectives/preflightSave", Just id -> case params' params of
      Just ({ manifest, modelUri, source } :: { manifest :: String, modelUri :: String, source :: String }) ->
        catchError
          ( do
              { errors, diagnostics } <- preflightSave (RoleInstance manifest) modelUri source
              pure [ respond id { errors, diagnostics } ]
          )
          (\e -> pure [ respondError id (-32603) ("Cannot validate this save: " <> Exception.message e) ])
      Nothing -> pure [ respondError id (-32602) "Invalid params" ]
    -- The ranges of the identity annotations in a source, for the editor's cleanup action.
    Just "perspectives/identityAnnotations", Just id -> case params' params of
      Just ({ source } :: { source :: String }) -> do
        Tuple parsed annotations <- liftAff $ runIndentParserWithIdentityAnnotations (normalizeTrailingWhitespace source) domain
        case parsed of
          Left e -> pure [ respondError id (-32602) ("The source does not parse: " <> show e) ]
          Right _ -> pure [ respond id (annotations <#> \a -> { range: { start: arcPosition2LspPosition a.start, end: arcPosition2LspPosition a.end } }) ]
      Nothing -> pure [ respondError id (-32602) "Invalid params" ]
    Just "perspectives/identityLocations", Just id -> case params' params of
      Just ({ uri, source } :: { uri :: String, source :: String }) -> do
        docs <- liftEffect $ Ref.read documents
        let
          locations = case OBJ.lookup uri docs of
            Just { text, analysisText: Just analysed, analysis: Just a } | text == source && analysed == source ->
              let
                lines = split (Pattern "\n") text
                ordinary = a.definitions <#> \d ->
                  { name: d.name, kind: d.kind, range: selectionRange lines d }
                indexed = a.indexedNames <#> \d ->
                  { name: d.name, kind: d.kind, range: fromMaybe (selectionRange lines d) (indexedDeclaration lines (d.line - 1) d.name) }
              in
                ordinary <> indexed
            _ -> []
        pure [ respond id locations ]
      Nothing -> pure [ respondError id (-32602) "Invalid params" ]
    -- Other requests are not supported.
    Just m, Just id -> pure [ respondError id (-32601) ("Method not found: " <> m) ]
    -- Other notifications (initialized, exit, $/cancelRequest, ...) are ignored.
    _, _ -> pure []

type PreflightInputs =
  { modelUri :: String
  , modelCuid :: String
  , modelUriReadable :: String
  , basedOnVersion :: Maybe String
  }

-- Resolve the same manifest arguments as ProcessArc, rather than guessing the baseline in the client.
preflightInputs :: RoleInstance -> MonadPerspectives PreflightInputs
preflightInputs manifest = do
  Value modelUri <- (manifest ##> getPropertyValues (CP $ CalculatedPropertyType MD.versionedModelURI)) >>= required "versioned model URI"
  Value modelCuid <- (manifest ##> getPropertyValues (CP $ CalculatedPropertyType MD.versionedModelManifestModelCuid)) >>= required "model CUID"
  Value modelUriReadable <- (manifest ##> getPropertyValues (CP $ CalculatedPropertyType MD.modelURIReadable)) >>= required "readable model URI"
  let readableBasedOn = EnumeratedRoleType "model://perspectives.domains#CouchdbManagement$VersionedModelManifest$BasedOnVersion"
  basedOnType <- Sidecar.toStable readableBasedOn
  when (basedOnType == readableBasedOn)
    $ throwError
    $ Exception.error "Cannot resolve the manifest's BasedOnVersion role."
  manifestContext <- manifest ##>> context
  basedOnRoles <- manifestContext ##= getRoleInstances (ENR basedOnType)
  basedOnVersion <- case basedOnRoles of
    [] -> pure Nothing
    [ basedOnRole ] -> do
      Value version <- (basedOnRole ##> (binding >=> getPropertyValues (CP $ CalculatedPropertyType MD.versionedModelURI))) >>= required "BasedOnVersion's versioned model URI"
      pure $ Just version
    _ -> throwError $ Exception.error "The manifest has multiple BasedOnVersion roles."
  pure { modelUri, modelCuid, modelUriReadable, basedOnVersion }
  where
  required :: forall a. String -> Maybe a -> MonadPerspectives a
  required description = case _ of
    Just value -> pure value
    Nothing -> throwError $ Exception.error ("The manifest has no " <> description <> ".")

preflightSave :: RoleInstance -> String -> String -> MonadPerspectives { errors :: Array String, diagnostics :: Array Diagnostic }
preflightSave manifest expectedModelUri source = do
  before <- preflightInputs manifest
  when (before.modelUri /= expectedModelUri)
    $ throwError
    $ Exception.error "The manifest's model URI changed; retry the save."
  result <- runSterileTransaction $
    loadAndCompileArcFile_ (ModelUri before.modelUri) source false before.modelCuid before.modelUriReadable before.basedOnVersion
  after <- preflightInputs manifest
  when (before /= after)
    $ throwError
    $ Exception.error "The manifest or its baseline changed during validation; retry the save."
  case result of
    Left errors -> do
      rendered <- renderMultiplePerspectivesErrors errors
      pure { errors: [ rendered ], diagnostics: error2Diagnostic <$> errors }
    Right _ -> pure { errors: [], diagnostics: [] }

-----------------------------------------------------------
-- DIAGNOSTICS
-----------------------------------------------------------
-- | Store the new text, analyse it and publish diagnostics,
-- | unless a newer version of the document arrived while we were analysing.
updateAndAnalyse :: String -> String -> Int -> MonadPerspectives (Array String)
updateAndAnalyse uri text version = do
  liftEffect $ modify_ (\docs -> insert uri { text, version, analysis: _.analysis =<< OBJ.lookup uri docs, analysisText: _.analysisText =<< OBJ.lookup uri docs } docs) documents
  { errors, warnings, analysis } <- analyseWithWarnings text
  docs <- liftEffect $ Ref.read documents
  case OBJ.lookup uri docs of
    Just doc | doc.version == version -> do
      liftEffect $ modify_ (insert uri doc { analysis = maybe doc.analysis Just analysis, analysisText = maybe doc.analysisText (const $ Just text) analysis }) documents
      pure [ publishDiagnostics uri version ((error2Diagnostic <$> errors) <> warnings) ]
    _ -> pure []

-- | Compiler warnings are collected in PerspectivesState. We take the ones produced by this analysis
-- | and restore the previous warnings, so analysing does not pollute the state.
analyseWithWarnings :: String -> MonadPerspectives { errors :: Array PerspectivesError, warnings :: Array Diagnostic, analysis :: Maybe Analysis }
analyseWithWarnings text = do
  previous <- getWarnings
  resetWarnings
  { errors, analysis } <- analyse text
  warnings <- getWarnings
  setWarnings previous
  let
    provenance = maybe [] _.provenanceDiagnostics analysis
    diagnostics = warnings <#> \warning ->
      fromMaybe (warning2Diagnostic warning.message) $ find (\diagnostic -> diagnostic.message == warning.message) provenance
  pure { errors, warnings: diagnostics, analysis }

-- | A sterile version of the compilation pipeline in Perspectives.TypePersistence.LoadArc:
-- | no stable identifiers, no caching, no storage.
analyse :: String -> MonadPerspectives { errors :: Array PerspectivesError, analysis :: Maybe Analysis }
analyse rawText = catchError analyse_ (\e -> pure { errors: [ Custom (show e) ], analysis: Nothing })
  where
  text :: String
  text = normalizeTrailingWhitespace rawText

  analyse_ :: MonadPerspectives { errors :: Array PerspectivesError, analysis :: Maybe Analysis }
  analyse_ = do
    r <- liftAff $ runIndentParser text domain
    case r of
      Left e -> pure { errors: [ parseError2PerspectivesError e ], analysis: Nothing }
      Right (ContextE rec@{ id: sourceIdReadable }) -> do
        let
          versionErrors = case modelUriVersion sourceIdReadable of
            Nothing -> [ Custom ("The domain declaration should be versioned (e.g. `domain model://example.org#Model@1.0`). Found: " <> sourceIdReadable) ]
            Just _ -> []
        Tuple result state <- liftAff $ runPhaseTwo_' (traverseDomain (ContextE rec { id = unversionedModelUri sourceIdReadable })) defaultDomeinFileRecord empty empty Nil
        case result of
          Left errs -> pure { errors: versionErrors <> errs, analysis: Just (mkAnalysis state.dfr state.namespaces) }
          Right (DomeinFile dr') -> do
            let
              dr'' = dr' { referredModels = delete dr'.id state.referredModels }
              phaseTwoAnalysis = Just (mkAnalysis dr'' state.namespaces)
            loadErrors <- catchError
              ( do
                  installedModelCuids <- getinstalledModelCuids fromLocalModels
                  for_ (over ModelUri unversionedModelUri <$> dr''.referredModels) (toStable installedModelCuids >=> retrieveDomeinFile)
                  pure []
              )
              (\e -> pure [ Custom ("A model this model depends on could not be loaded: " <> show e) ])
            if not (null loadErrors) then pure { errors: versionErrors <> loadErrors, analysis: phaseTwoAnalysis }
            else do
              x <- phaseThree dr'' state.postponedStateQualifiedParts state.screens
              case x of
                Left errs -> pure { errors: versionErrors <> errs, analysis: phaseTwoAnalysis }
                Right (Tuple correctedDFR queries) -> do
                  typeCheckErrors <- checkDomeinFile (DomeinFile correctedDFR)
                  Tuple provenance _ <- runPhaseTwo_'
                    ( withDomeinFile correctedDFR.id (DomeinFile correctedDFR) do
                        void $ lift $ modify \s -> s { invertedQueries = queries }
                        warnings <- propertyProvenanceWarnings
                        origins <- originFilterWarnings
                        provenanceDiagnostics <- lift $ lift $ for warnings \warning -> do
                          readers <- filterA isOnlookerReceiver (fromMaybe [] $ provenanceReceivers warning)
                          readable <- humanizePerspectivesWarning warning
                          readableReaders <- traverse toReadable readers
                          pure $ provenanceWarning2Diagnostic readable readableReaders
                        originDiagnostics <- lift $ lift $ for origins \warning ->
                          originFilterWarning2Diagnostic <$> humanizePerspectivesWarning warning
                        pure $ provenanceDiagnostics <> originDiagnostics
                    )
                    correctedDFR
                    empty
                    empty
                    Nil
                  case provenance of
                    Left errs -> pure { errors: versionErrors <> typeCheckErrors <> errs, analysis: phaseTwoAnalysis }
                    Right diagnostics -> pure
                      { errors: versionErrors <> typeCheckErrors
                      , analysis: Just ((mkAnalysis correctedDFR state.namespaces) { provenanceDiagnostics = diagnostics })
                      }

isOnlookerReceiver :: RoleType -> MonadPerspectives Boolean
isOnlookerReceiver role = do
  readable <- toReadable role
  onlooker <- toReadable (ENR (EnumeratedRoleType onlookers))
  if readable == onlooker then pure true
  else case role of
    ENR r -> getEnumeratedRole r >>= bindingEqualsOrSpecialisesOnlookers
    CR r -> getCalculatedRole r >>= toOnlookerCR >>= pure <<< isJust

-- | The model under analysis itself is not remapped, only its dependencies.
toStable :: StableIdMappingForModel -> ModelUri Readable -> MonadPerspectives (ModelUri Stable)
toStable m idfid@(ModelUri mUri) = case Map.lookup (ModelUri mUri) m of
  Nothing -> pure $ toStableModelUri idfid
  Just (ModelUri s) -> pure $ ModelUri s

-----------------------------------------------------------
-- DEFINITIONS
-----------------------------------------------------------
-- | All type definitions that have a source position. States have no position and are not included.
mkAnalysis :: forall f. DomeinFileRecord f -> Object String -> Analysis
mkAnalysis dfr namespaces =
  { definitions: filter (\d -> d.line >= 1) $ concat
      [ defs "context" (_.pos <<< unwrap) dfr.contexts
      , defs "enumeratedRole" (_.pos <<< unwrap) dfr.enumeratedRoles
      , defs "calculatedRole" (_.pos <<< unwrap) dfr.calculatedRoles
      , defs "enumeratedProperty" (_.pos <<< unwrap) dfr.enumeratedProperties
      , defs "calculatedProperty" (_.pos <<< unwrap) dfr.calculatedProperties
      , defs "view" (_.pos <<< unwrap) dfr.views
      ]
  , namespaces
  , provenanceDiagnostics: []
  , contexts: dfr.contexts
  , enumeratedRoles: dfr.enumeratedRoles
  , calculatedRoles: dfr.calculatedRoles
  , indexedNames: filter (\d -> d.line >= 1) $
      ( catMaybes $ toUnfoldable dfr.contexts <#> \(Tuple _ (Context c)) -> c.indexedContext <#> \i ->
          let ArcPosition { line, column } = c.pos in { name: unwrap i, kind: "indexedContext", line, column }
      )
        <>
          ( catMaybes $ toUnfoldable dfr.enumeratedRoles <#> \(Tuple _ (EnumeratedRole r)) -> r.indexedRole <#> \i ->
              let ArcPosition { line, column } = r.pos in { name: unwrap i, kind: "indexedRole", line, column }
          )
  }
  where
  defs :: forall a. String -> (a -> ArcPosition) -> Object a -> Array Definition
  defs kind getPos obj = (\(Tuple name a) -> let ArcPosition { line, column } = getPos a in { name, kind, line, column }) <$> toUnfoldable obj

-- | How the name under the cursor resolves.
resolutionAt :: Object Document -> String -> Position -> Resolution
resolutionAt docs uri position = case OBJ.lookup uri docs of
  Just { text, analysis: Just { definitions, namespaces } } ->
    let
      lines = split (Pattern "\n") text
    in
      case nameAt (fromMaybe "" (lines !! position.line)) position.character of
        Nothing -> Unresolved
        Just name -> resolve definitions namespaces (enclosingScope definitions lines (position.line + 1)) name
  _ -> Unresolved

definition :: String -> Position -> MonadPerspectives (Array Location)
definition uri position = do
  docs <- liftEffect $ Ref.read documents
  case resolutionAt docs uri position, OBJ.lookup uri docs of
    Local ds, Just { text } -> let lines = split (Pattern "\n") text in pure $ (\d -> { uri, range: selectionRange lines d }) <$> ds
    External qualifiedName, _ -> case indexedDefinitions docs qualifiedName of
      [] -> externalDefinition qualifiedName
      locations -> pure locations
    _, _ -> pure []

-- | The `indexed` declarations of the name in the open documents.
indexedDefinitions :: Object Document -> String -> Array Location
indexedDefinitions docs name = concat $ (toUnfoldable docs :: Array (Tuple String Document)) <#> \(Tuple u doc) -> case doc.analysis of
  Just a ->
    let
      lines = split (Pattern "\n") doc.text
    in
      filter (\d -> d.name == name) a.indexedNames <#> \d -> { uri: u, range: fromMaybe (selectionRange lines d) (indexedDeclaration lines (d.line - 1) name) }
  Nothing -> []

-----------------------------------------------------------
-- REFERENCES
-----------------------------------------------------------
-- | All places in the open documents where the type under the cursor is referred to (declarations included).
referencesAt :: String -> Position -> MonadPerspectives (Array Location)
referencesAt uri position = do
  docs <- liftEffect $ Ref.read documents
  let
    targets = case resolutionAt docs uri position of
      Local ds -> _.name <$> ds
      External q -> [ q ]
      Unresolved -> []
  if null targets then pure []
  else concat <$> for (toUnfoldable docs :: Array (Tuple String Document)) \(Tuple u doc) -> case doc.analysis of
    Just a -> pure $ { uri: u, range: _ } <$> references a.definitions a.namespaces (split (Pattern "\n") doc.text) targets
    Nothing -> pure []

-----------------------------------------------------------
-- PERSPECTIVES ON A TYPE
-----------------------------------------------------------
-- | `location` is that of the perspective (or, lacking its position, of the declaration of the user role).
type PerspectiveHolder = { user :: String, location :: Location }

-- | `kind` is the kind of definition of the target (e.g. `enumeratedRole`, `calculatedProperty`), or `unknown`.
type PerspectivesOn = { target :: String, kind :: String, users :: Array PerspectiveHolder }

-- | The user roles, in all open documents, with a perspective on the role or property under the cursor.
perspectivesOn :: String -> Position -> MonadPerspectives (Maybe PerspectivesOn)
perspectivesOn uri position = do
  docs <- liftEffect $ Ref.read documents
  case OBJ.lookup uri docs, resolutionAt docs uri position of
    Just { analysis: Just _ }, Local ds -> Just <$> forTargets docs (_.name <$> ds) (maybe "unknown" _.kind (head ds))
    Just { analysis: Just a }, External q -> do
      mrole <- roleView a q
      kind <- case mrole of
        Just _ -> pure "enumeratedRole"
        Nothing -> maybe "unknown" (const "context") <$> contextView a q
      Just <$> forTargets docs [ q ] kind
    _, _ -> pure Nothing
  where
  forTargets :: Object Document -> Array String -> String -> MonadPerspectives PerspectivesOn
  forTargets docs targets kind = do
    users <- concat <$> for (toUnfoldable docs :: Array (Tuple String Document)) \(Tuple u doc) -> case doc.analysis of
      Just a -> do
        let lines = split (Pattern "\n") doc.text
        holders <- usersWithPerspectiveOn a targets
        pure $ catMaybes $ holders <#> \{ user, pos } -> case pos of
          Just (ArcPosition { line, column }) ->
            let
              start = { line: line - 1, character: column - 1 }
            in
              Just { user, location: { uri: u, range: { start, end: start { character = String.length (fromMaybe "" (lines !! (line - 1))) } } } }
          Nothing -> (\d -> { user, location: { uri: u, range: selectionRange lines d } }) <$> head (filter (\d -> d.name == user) a.definitions)
      Nothing -> pure []
    pure { target: fromMaybe "" (head targets), kind, users }

-- | The (readable) user roles in the analysis that have a perspective on one of the targets: either a role
-- | that is (one of) the object(s) of the perspective, or a property in its `props` or `view`.
-- | A perspective on all properties (`props`) covers the properties of its object roles.
-- | One entry per perspective, with the position where the perspective starts.
usersWithPerspectiveOn :: Analysis -> Array String -> MonadPerspectives (Array { user :: String, pos :: Maybe ArcPosition })
usersWithPerspectiveOn a targets = concat <$> for userRoles \(Tuple user perspectives) ->
  catMaybes <$> for perspectives \p@(Perspective { perspectiveStartPosition }) -> do
    hit <- onTarget p
    pure if hit then Just { user, pos: perspectiveStartPosition } else Nothing
  where
  userRoles :: Array (Tuple String (Array Perspective))
  userRoles = ((\(Tuple n (EnumeratedRole r)) -> Tuple n r.perspectives) <$> toUnfoldable a.enumeratedRoles)
    <> ((\(Tuple n (CalculatedRole r)) -> Tuple n r.perspectives) <$> toUnfoldable a.calculatedRoles)

  onTarget :: Perspective -> MonadPerspectives Boolean
  onTarget (Perspective p) =
    let
      objects = roletype2string <$> p.roleTypes
      propertySets = concat (fromFoldable (EM.values p.propertyVerbs)) <#> \(PropertyVerbs pset _) -> pset
    in
      if any (\o -> elem o targets) objects then pure true
      else if any (explicitHit) propertySets then pure true
      else if any isUniversal propertySets then do
        props <- concat <$> for objects (\o -> roleProperties (roleView a) [] o)
        pure $ any (\m -> elem m.name targets) props
      else pure false

  explicitHit (PSet ps) = any (\pt -> elem (propertytype2string pt) targets) ps
  explicitHit _ = false

  isUniversal Universal = true
  isUniversal _ = false

-----------------------------------------------------------
-- COMPLETION
-----------------------------------------------------------
type CompletionItem = { label :: String, kind :: Int, detail :: String, sortText :: String }

-- | Inside the property list of `props (...)` in a perspective: all properties of the object of the perspective
-- | (its own, from aspects and from its filler restriction). For a calculated role, the properties of its range.
completion :: String -> Position -> MonadPerspectives (Array CompletionItem)
completion uri position = do
  docs <- liftEffect $ Ref.read documents
  case OBJ.lookup uri docs of
    Just { text, analysis: Just a } -> do
      let lines = split (Pattern "\n") text
      case propertyListObjectAt lines position.line position.character of
        Nothing -> pure []
        Just { name, line } -> do
          let
            object = case resolve a.definitions a.namespaces (enclosingScope a.definitions lines line) name of
              Local ds -> _.name <$> head ds
              External q -> Just q
              Unresolved -> Nothing
          case object of
            Nothing -> pure []
            Just o -> do
              props <- case OBJ.lookup o a.calculatedRoles of
                Just (CalculatedRole { calculation: Q qfd }) -> case range qfd of
                  RDOM adt -> adtProperties (roleView a) [] ((\(RoleInContext { role }) -> unwrap role) <$> adt)
                  _ -> pure []
                Just _ -> pure []
                Nothing -> roleProperties (roleView a) [] o
              pure $ props <#> \m -> { label: localName m.name, kind: 10, detail: m.name, sortText: localName m.name }
    _ -> pure []

-----------------------------------------------------------
-- MEMBERS
-----------------------------------------------------------
-- | `origin` is the (readable) type that declares the member: the type itself or one of its aspects.
type Member = { name :: String, kind :: String, origin :: String, location :: N.Nullable Location }

-- | `kind` is either "properties" (of an enumerated role) or "roles" (of a context).
type Members = { owner :: String, kind :: String, members :: Array Member }

-- | The members of a type, as readable names, the (readable) aspects whose members it also has,
-- | and (for roles) the restriction on its fillers, whose properties it has too.
type TypeView = { name :: String, members :: Array { name :: String, kind :: String }, aspects :: Array String, filler :: Maybe (ADT String) }

-- | All properties of the role, or all roles of the context, under the cursor, including those from aspects (recursively)
-- | and, for roles, from the filler restriction.
members :: String -> Position -> MonadPerspectives (Maybe Members)
members uri position = do
  docs <- liftEffect $ Ref.read documents
  case OBJ.lookup uri docs of
    Just { text, analysis: Just a } -> case resolutionAt docs uri position of
      Local ds -> maybe (pure Nothing) (forName a text <<< _.name) (head ds)
      External q -> forName a text q
      Unresolved -> pure Nothing
    _ -> pure Nothing
  where
  forName :: Analysis -> String -> String -> MonadPerspectives (Maybe Members)
  forName a text name = do
    mrole <- roleView a name
    case mrole of
      Just _ -> Just <<< { owner: name, kind: "properties", members: _ } <$> (roleProperties (roleView a) [] name >>= traverseLocate a text)
      Nothing -> do
        mctxt <- contextView a name
        case mctxt of
          Just _ -> Just <<< { owner: name, kind: "roles", members: _ } <$> (collect (contextView a) name >>= traverseLocate a text)
          Nothing -> pure Nothing

  traverseLocate :: Analysis -> String -> Array { name :: String, kind :: String, origin :: String } -> MonadPerspectives (Array Member)
  traverseLocate a text ms = for ms \m -> do
    loc <- locate a text m.name
    pure { name: m.name, kind: m.kind, origin: m.origin, location: maybe N.null N.notNull loc }

  locate :: Analysis -> String -> String -> MonadPerspectives (Maybe Location)
  locate a text name = case filter (\d -> d.name == name) a.definitions of
    [] -> head <$> catchError (externalDefinition name) (\_ -> pure [])
    ds -> pure $ (\d -> { uri, range: selectionRange (split (Pattern "\n") text) d }) <$> head ds

-- | Breadth-first over the aspect hierarchy; the first declaration of a name wins.
collect :: (String -> MonadPerspectives (Maybe TypeView)) -> String -> MonadPerspectives (Array { name :: String, kind :: String, origin :: String })
collect view root = go [ root ] [] []
  where
  go todo visited acc = case uncons todo of
    Nothing -> pure acc
    Just { head: t, tail } | elem t visited -> go tail visited acc
    Just { head: t, tail } -> do
      mv <- catchError (view t) (\_ -> pure Nothing)
      case mv of
        Nothing -> go tail (snoc visited t) acc
        Just v -> go (tail <> v.aspects) (snoc visited t)
          (acc <> ((\m -> { name: m.name, kind: m.kind, origin: v.name }) <$> filter (\m -> not (any (\x -> x.name == m.name) acc)) v.members))

type Origined = { name :: String, kind :: String, origin :: String }

-- | The properties of a role: its own, then those of its aspects, then those of its filler restriction (all recursively).
-- | Like `Perspectives.Representation.Class.Role.allProperties`, a PROD of fillers contributes the union
-- | and a SUM the intersection of their properties. The first declaration of a name wins.
roleProperties :: (String -> MonadPerspectives (Maybe TypeView)) -> Array String -> String -> MonadPerspectives (Array Origined)
roleProperties view visited role
  | elem role visited = pure []
  | otherwise =
      do
        mv <- catchError (view role) (\_ -> pure Nothing)
        case mv of
          Nothing -> pure []
          Just v -> do
            let visited' = snoc visited role
            fromAspects <- for v.aspects (roleProperties view visited')
            fromFiller <- maybe (pure []) (adtProperties view visited') v.filler
            pure $ dedupe (((\m -> { name: m.name, kind: m.kind, origin: v.name }) <$> v.members) <> concat fromAspects <> fromFiller)

-- | The properties of an ADT of roles: a PROD contributes the union and a SUM the intersection of the properties of its terms.
adtProperties :: (String -> MonadPerspectives (Maybe TypeView)) -> Array String -> ADT String -> MonadPerspectives (Array Origined)
adtProperties view vis adt = case adt of
  ST r -> roleProperties view vis r
  UET r -> roleProperties view vis r
  PROD as -> dedupe <<< concat <$> for as (adtProperties view vis)
  SUM as -> do
    alternatives <- for as (adtProperties view vis)
    pure case uncons alternatives of
      Nothing -> []
      Just { head: first, tail: rest } -> filter (\m -> all (any (\x -> x.name == m.name)) rest) first

dedupe :: Array Origined -> Array Origined
dedupe = foldl (\acc m -> if any (\x -> x.name == m.name) acc then acc else snoc acc m) []

propertyKind :: PropertyType -> String
propertyKind (ENP _) = "enumeratedProperty"
propertyKind (CP _) = "calculatedProperty"

roleKind :: RoleType -> String
roleKind (ENR _) = "enumeratedRole"
roleKind (CR _) = "calculatedRole"

-- | An enumerated role by readable name, from the analysed model or else from the installed model that defines it.
roleView :: Analysis -> String -> MonadPerspectives (Maybe TypeView)
roleView a name = case OBJ.lookup name a.enumeratedRoles of
  Just (EnumeratedRole r) -> pure $ Just
    { name: unwrap r.readableName
    , members: (\p -> { name: propertytype2string p, kind: propertyKind p }) <$> r.properties
    , aspects: (\(RoleInContext { role }) -> unwrap role) <$> r.roleAspects
    , filler: map (\(RoleInContext { role }) -> unwrap role) <$> r.binding
    }
  Nothing -> installedType name \(DomeinFile df) -> case OBJ.lookup (stableName name df.toStableEnumeratedRoleType EnumeratedRoleType unwrap) df.enumeratedRoles of
    Nothing -> pure Nothing
    Just (EnumeratedRole r) -> do
      ms <- for r.properties \p -> { name: _, kind: propertyKind p } <$> readablePropertyName p
      aspects <- for r.roleAspects \(RoleInContext { role }) -> readableRoleName (ENR role)
      filler <- for r.binding (traverse \(RoleInContext { role }) -> readableRoleName (ENR role))
      pure $ Just { name: unwrap r.readableName, members: ms, aspects, filler }

-- | A context by readable name, from the analysed model or else from the installed model that defines it.
contextView :: Analysis -> String -> MonadPerspectives (Maybe TypeView)
contextView a name = case OBJ.lookup name a.contexts of
  Just (Context c) -> pure $ Just
    { name: unwrap c.readableName
    , members: (\rt -> { name: roletype2string rt, kind: roleKind rt }) <$> (c.contextRol <> c.gebruikerRol <> c.rolInContext)
    , aspects: unwrap <$> c.contextAspects
    , filler: Nothing
    }
  Nothing -> installedType name \(DomeinFile df) -> case OBJ.lookup (stableName name df.toStableContextType ContextType unwrap) df.contexts of
    Nothing -> pure Nothing
    Just (Context c) -> do
      ms <- for (c.contextRol <> c.gebruikerRol <> c.rolInContext) \rt -> { name: _, kind: roleKind rt } <$> readableRoleName rt
      aspects <- for c.contextAspects \ct -> catchError ((\(Context c') -> unwrap c'.readableName) <$> getContext ct) (\_ -> pure (unwrap ct))
      pure $ Just { name: unwrap c.readableName, members: ms, aspects, filler: Nothing }

installedType :: String -> (DomeinFile Stable -> MonadPerspectives (Maybe TypeView)) -> MonadPerspectives (Maybe TypeView)
installedType name f = case typeUri2ModelUri name of
  Nothing -> pure Nothing
  Just modelUri -> catchError (retrieveInstalledModel modelUri >>= f) (\_ -> pure Nothing)

-- | Readable names of types in installed models (whose members are stable identifiers).
readablePropertyName :: PropertyType -> MonadPerspectives String
readablePropertyName p = catchError
  ( case p of
      ENP t -> (\x -> unwrap (unwrap x).readableName) <$> getEnumeratedProperty t
      CP t -> (\x -> unwrap (unwrap x).readableName) <$> getCalculatedProperty t
  )
  (\_ -> pure (propertytype2string p))

readableRoleName :: RoleType -> MonadPerspectives String
readableRoleName rt = catchError
  ( case rt of
      ENR t -> (\x -> unwrap (unwrap x).readableName) <$> getEnumeratedRole t
      CR t -> (\x -> unwrap (unwrap x).readableName) <$> getCalculatedRole t
  )
  (\_ -> pure (roletype2string rt))

stableName :: forall t. Ord t => String -> EncodableMap t t -> (String -> t) -> (t -> String) -> String
stableName name toStableMap wrap unwrap' = maybe name unwrap' (EM.lookup (wrap name) toStableMap)

-- | Look up a (readable) qualified type name in the installed model that defines it.
externalDefinition :: String -> MonadPerspectives (Array Location)
externalDefinition qualifiedName = case typeUri2ModelUri qualifiedName of
  Nothing -> pure []
  Just modelUri -> do
    DomeinFile df <- retrieveInstalledModel modelUri
    let
      find :: forall a. Object a -> (a -> ArcPosition) -> String -> Maybe ArcPosition
      find obj getPos s = getPos <$> OBJ.lookup s obj
      candidates = catMaybes
        [ find df.contexts (_.pos <<< unwrap) (stableName qualifiedName df.toStableContextType ContextType unwrap)
        , find df.enumeratedRoles (_.pos <<< unwrap) (stableName qualifiedName df.toStableEnumeratedRoleType EnumeratedRoleType unwrap)
        , find df.calculatedRoles (_.pos <<< unwrap) (stableName qualifiedName df.toStableCalculatedRoleType CalculatedRoleType unwrap)
        , find df.enumeratedProperties (_.pos <<< unwrap) (stableName qualifiedName df.toStableEnumeratedPropertyType EnumeratedPropertyType unwrap)
        , find df.calculatedProperties (_.pos <<< unwrap) (stableName qualifiedName df.toStableCalculatedPropertyType CalculatedPropertyType unwrap)
        , find df.views (_.pos <<< unwrap) (stableName qualifiedName df.toStableViewType ViewType unwrap)
        ]
      lines = split (Pattern "\n") df.arc
      sourceUri = modelSourceScheme <> unversionedModelUri modelUri
    pure case candidates of
      -- Not a type: it may be the name of an indexed context or role.
      [] -> maybe [] (\range -> [ { uri: sourceUri, range } ]) (indexedDeclaration lines 0 qualifiedName)
      _ -> (\(ArcPosition { line, column }) -> { uri: sourceUri, range: selectionRange lines { name: qualifiedName, kind: "", line, column } }) <$> candidates

retrieveInstalledModel :: String -> MonadPerspectives (DomeinFile Stable)
retrieveInstalledModel modelUri = do
  installedModelCuids <- getinstalledModelCuids fromLocalModels
  toStable installedModelCuids (ModelUri (unversionedModelUri modelUri)) >>= retrieveDomeinFile

-- | The ARC source of an installed model, given a `perspectives-model:` uri.
modelSource :: String -> MonadPerspectives (Maybe String)
modelSource uri = case stripPrefix (Pattern modelSourceScheme) uri of
  Nothing -> pure Nothing
  Just modelUri -> do
    DomeinFile { arc } <- retrieveInstalledModel modelUri
    pure if arc == "" then Nothing else Just arc
