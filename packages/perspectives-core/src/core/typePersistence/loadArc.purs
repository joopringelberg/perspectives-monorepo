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

module Perspectives.TypePersistence.LoadArc where

import Control.Alt (void)
import Control.Monad.Error.Class (catchError, throwError)
import Control.Monad.Trans.Class (lift)
import Data.MediaType (MediaType(..))
import Effect.Aff.Class (liftAff)
import Data.Array (delete, filter, find, null)
import Data.Bifunctor (lmap)
import Data.Either (Either(..))
import Data.Foldable (for_)
import Data.List (List(..))
import Data.Map (lookup)
import Data.Maybe (Maybe(..), isNothing, maybe)
import Data.String (Pattern(..), drop, lastIndexOf)
import Data.Newtype (over, unwrap)
import Data.String.Regex (Regex, replace) as Regex
import Data.String.Regex.Flags (noFlags)
import Data.String.Regex.Unsafe (unsafeRegex)
import Data.String.Common (joinWith)
import Data.Tuple (Tuple(..))
import Data.Unit (unit)
import Effect.Class (liftEffect)
import Effect.Exception (error)
import Foreign (unsafeToForeign)
import Foreign.Object (Object, empty)
import Foreign.Object (fromFoldable, lookup, values) as OBJ
import Parsing (ParseError(..))
import Perspectives.Checking.PerspectivesTypeChecker (checkDomeinFile)
import Perspectives.Assignment.StateCache (clearModelStates)
import Perspectives.CoreTypes (MonadPerspectives, MonadPerspectivesTransaction)
import Perspectives.DomeinCache (retrieveDomeinFile, storeDomeinFileInCache)
import Perspectives.DomeinFile (DomeinFile(..), DomeinFileRecord, defaultDomeinFileRecord, deriveModelDependencies, stampDomeinFileTypeVersion)
import Perspectives.Extern.Couchdb (installModelLocally)
import Perspectives.Identifiers (isModelUri, modelUriVersion, unversionedModelUri)
import Perspectives.InvertedQuery.Storable (StoredQueries, removeInvertedQueriesContributedByModel)
import Perspectives.Parsing.Arc (domain)
import Perspectives.Parsing.Arc.AST (ContextE(..), IdentityAnnotation(..), IdentityAnnotationE)
import Perspectives.Parsing.Arc.IndentParser (position2ArcPosition, runIndentParserWithIdentityAnnotations)
import Perspectives.Parsing.Arc.Position (ArcPosition(..))
import Perspectives.Parsing.Arc.PhaseThree (phaseThree)
import Perspectives.Parsing.Arc.PhaseTwo (traverseDomain)
import Perspectives.Parsing.Arc.PhaseTwoDefs (PhaseTwoState, runPhaseTwo_', toStableModelUri)
import Perspectives.Parsing.Messages (MultiplePerspectivesErrors, PerspectivesError(..))
import Perspectives.Persistence.API (addAttachment, retrieveDocumentVersion, toFile)
import Perspectives.Persistent (modelDatabaseName)
import Perspectives.PerspectivesState (clearQueryCache)
import Perspectives.ResourceIdentifiers (resourceIdentifier2WriteDocLocator, takeGuid)
import Perspectives.SideCar.PhantomTypedNewtypes (Readable)
import Perspectives.Sidecar.NormalizeTypeNames (StableIdMappingForModel, getinstalledModelCuids, normalizeInvertedQueries, normalizeTypes)
import Perspectives.Representation.CalculatedProperty (CalculatedProperty(..))
import Perspectives.Representation.CalculatedRole (CalculatedRole(..))
import Perspectives.Representation.Context (Context(..))
import Perspectives.Representation.EnumeratedProperty (EnumeratedProperty(..))
import Perspectives.Representation.EnumeratedRole (EnumeratedRole(..))
import Perspectives.Representation.View (View(..))
import Perspectives.Sidecar.IdentityDecisions (AnnotatedDeclaration, decideIdentities)
import Perspectives.Sidecar.StableIdMapping (ContextUri(..), ModelUri(..), Stable, StableIdMapping, fromLocalModels, fromRepository, idUriForContext, loadStableMapping)
import Perspectives.Sidecar.UniqueTypeNames as UTN
import Prelude (bind, discard, map, pure, show, ($), (&&), (+), (/=), (<<<), (<>), (==), (>=>), (<$>), (<#>), (>>=), (||))
import Simple.JSON (writeJSON)

-- | The functions in this module load Arc files and parse and compile them to DomeinFiles.
-- | Some functions expect a CRL file with the same name and add the instances found in them
-- | to the DomeinFile.
-- | Notice that these functions are more about creating DomeinFiles than about using them.
-- | A function to start using a particular model, by
-- |  * downloading the DomeinFile
-- |  * installing it in the local Couchdb installation
-- |  * and adding the Domain instances to the local Couchdb installation,
-- |  * can be found in the module Perspectives.Extern.Couchdb.

type Source = String

-- | Parses and compiles the ARC file to a DomeinFile. 
-- | Parameter `saveInCache` determines whether to cache the DomeinFIle. Does not store the DomeinFile.
-- | However, will load, cache and store dependencies of the model.
-- | ModelUri should be Stable and versioned.
-- | modelUriReadable should be the Readable ModelUri with version for error reporting.
loadAndCompileArcFile_ :: ModelUri Stable -> Source -> Boolean -> String -> String -> Maybe String -> MonadPerspectivesTransaction (Either (Array PerspectivesError) (Tuple (DomeinFile Stable) (Tuple StoredQueries StableIdMapping)))
loadAndCompileArcFile_ dfid text saveInCache modelCuid modelUriReadable mbasedOnVersion = do
  Tuple _ result <- loadAndCompileArcFileWithBaseline_ dfid text saveInCache modelCuid modelUriReadable mbasedOnVersion
  pure result

-- | Return the exact sidecar used for compilation along with the compilation result.
loadAndCompileArcFileWithBaseline_ :: ModelUri Stable -> Source -> Boolean -> String -> String -> Maybe String -> MonadPerspectivesTransaction (Tuple (Maybe StableIdMapping) (Either (Array PerspectivesError) (Tuple (DomeinFile Stable) (Tuple StoredQueries StableIdMapping))))
loadAndCompileArcFileWithBaseline_ dfid text saveInCache modelCuid modelUriReadable mbasedOnVersion = do
  -- Retrieve existing sidecar (if any) from repository. domeinFilename should be Stable.
  mMapping <- lift $ loadStableMapping dfid fromRepository
  version <- case modelUriVersion (unwrap dfid) of
    Nothing -> throwError $ error ("ModelUri " <> show dfid <> " is expected to be versioned.")
    Just v -> pure v
  case mMapping of
    -- The case below is when we compile a version that hasn't been compiled before.
    Nothing -> do
      mmapping <- case mbasedOnVersion of
        -- In this case, we take the mapping from the indicated version, from the Repository.
        Just basedOnVersion -> lift $ loadStableMapping (ModelUri basedOnVersion) fromRepository
        -- In this case, we take the mapping from the local models (stored under unversioned document names).
        Nothing -> lift $ loadStableMapping (over ModelUri unversionedModelUri dfid) fromLocalModels
      case mbasedOnVersion of
        -- An expected baseline is missing: stop rather than give existing types new identities.
        Just basedOnVersion | isNothing mmapping -> pure $ Tuple Nothing $ Left
          [ Custom ("The stable identity mapping (stableIdMapping.json) of BasedOnVersion " <> basedOnVersion <> " is missing, so identities cannot be preserved. Restore that mapping or choose another BasedOnVersion.") ]
        -- Without a mapping we generate new CUIDs. Most likely this is the first version ever for this model.
        _ -> do
          result <- loadAndCompileArcFileWithSidecar_ (over ModelUri unversionedModelUri dfid) text saveInCache mmapping modelCuid modelUriReadable (Just version)
          pure $ Tuple mmapping result
    -- The case below is when we've compiled this version before.
    Just _ -> do
      result <- loadAndCompileArcFileWithSidecar_ (over ModelUri unversionedModelUri dfid) text saveInCache mMapping modelCuid modelUriReadable (Just version)
      pure $ Tuple mMapping result

-- | Parses and compiles the ARC file and persists all compilation products locally:
-- | 1. the DomeinFile in the local models database,
-- | 2. the inverted queries in the local inverted-query database,
-- | 3. the stable-id mapping as `stableIdMapping.json` attachment on the local model document.
-- | If compilation fails, returns the compilation errors unchanged.
-- | `mExistingMapping`, if given, is reused as the basis for stable-id assignment (e.g. the mapping
-- | produced by a previous compilation of the same source elsewhere), so no new CUIDs are coined for
-- | the types and individuals it already covers.
-- | Otherwise reuse the installed model's mapping; if none exists, use the normal repository /
-- | `mbasedOnVersion` mapping lookup. Recompiling an installed model must preserve its stable IDs.
-- | Replaces its previous inverted queries and invalidates cached queries and state definitions
-- | before installation can evaluate the new model's initial instances.
-- | NOTE: this function is only used from module Test.SinglePDRScaffold and Test.Layer3Scaffold
loadCompileAndStoreArcFile_ :: ModelUri Stable -> Source -> Boolean -> String -> String -> Maybe String -> Maybe StableIdMapping -> MonadPerspectivesTransaction (Either (Array PerspectivesError) (Tuple (DomeinFile Stable) (Tuple StoredQueries StableIdMapping)))
loadCompileAndStoreArcFile_ dfid text saveInCache modelCuid modelUriReadable mbasedOnVersion mExistingMapping = do
  version <- case modelUriVersion (unwrap dfid) of
    Nothing -> throwError $ error ("ModelUri " <> show dfid <> " is expected to be versioned.")
    Just v -> pure v
  mapping <- case mExistingMapping of
    Just _ -> pure mExistingMapping
    Nothing -> lift $ loadStableMapping (over ModelUri unversionedModelUri dfid) fromLocalModels
  result <- case mapping of
    Nothing -> loadAndCompileArcFile_ dfid text saveInCache modelCuid modelUriReadable mbasedOnVersion
    Just _ -> loadAndCompileArcFileWithSidecar_
      (over ModelUri unversionedModelUri dfid)
      text
      saveInCache
      mapping
      modelCuid
      modelUriReadable
      (Just version)
  case result of
    Left errs -> pure $ Left errs
    Right (Tuple df@(DomeinFile dfr@{ id }) (Tuple invertedQueries mapping')) -> do
      lift do
        removeInvertedQueriesContributedByModel id
        clearQueryCache
        void $ pure $ clearModelStates id
      -- Install the compiled model locally so initial instances and dependencies are handled the same way
      -- as in addModelToLocalStore_.
      installModelLocally (Tuple dfr empty) true invertedQueries
      -- Persist the stable mapping sidecar as attachment on the local model document.
      db <- lift modelDatabaseName
      { documentName } <- lift $ resourceIdentifier2WriteDocLocator (unwrap id)
      mRev <- lift $ retrieveDocumentVersion db documentName
      mappingFile <- liftEffect $ toFile "stableIdMapping.json" "application/json" (unsafeToForeign $ writeJSON mapping')
      void $ lift $ addAttachment db documentName mRev "stableIdMapping.json" mappingFile (MediaType "application/json")
      pure $ Right (Tuple df (Tuple invertedQueries mapping'))

-- New: sidecar-aware API that returns the updated mapping with results.
-- | ModelUri should be Stable and unversioned.
-- | Version should equal the version of the domain declaration in the ARC file.
-- | modelUriReadable should be the Readable ModelUri with version for error reporting.
loadAndCompileArcFileWithSidecar_ :: ModelUri Stable -> Source -> Boolean -> Maybe StableIdMapping -> String -> String -> Maybe String -> MonadPerspectivesTransaction (Either (Array PerspectivesError) (Tuple (DomeinFile Stable) (Tuple StoredQueries StableIdMapping)))
loadAndCompileArcFileWithSidecar_ dfid@(ModelUri stableModelUri) rawText saveInCache mMapping modelCuid modelUriReadable mversion =
  catchError
    ( do
        Tuple (r :: Either ParseError ContextE) annotations <- lift $ liftAff $ runIndentParserWithIdentityAnnotations text domain
        case r of
          Left e -> pure $ Left [ parseError2PerspectivesError e ]
          Right rec@(ContextE { id: sourceIdReadable }) -> do
            -- sourceIdReadable should be versioned.
            -- If we have a mapping, it is sure to have the enclosing Domein context, so then we can map ModelUri Readable to ModelUri Stable.
            mversionOfSourceIdReadable <- pure $ modelUriVersion sourceIdReadable
            case mversionOfSourceIdReadable, mversion of
              Nothing, _ -> throwError $ error ("The domain declaration in the ARC file should be versioned. Found: " <> show sourceIdReadable)
              Just _, Nothing -> compileIt annotations rec
              Just versionInArc, Just version ->
                if versionInArc /= version then throwError $ error ("The version in the domain declaration in the ARC file should match the version in the function argument. Found version " <> show versionInArc <> " but expected " <> show version)
                else compileIt annotations rec
    )
    (\e -> pure $ Left [ Custom (show e) ])

  where
  -- Strip trailing whitespace beyond a single newline so the parser (which requires exactly
  -- one trailing newline and no trailing blank lines) always succeeds.
  text :: String
  text = normalizeTrailingWhitespace rawText

  compileIt :: Array IdentityAnnotationE -> ContextE -> MonadPerspectivesTransaction (Either (Array PerspectivesError) (Tuple (DomeinFile Stable) (Tuple StoredQueries StableIdMapping)))
  compileIt annotations (ContextE rec@{ id: sourceIdReadable, pos }) =
    if testModelName (unversionedModelUri sourceIdReadable) then do
      unversionedCtxt <- pure $ ContextE rec { id = unversionedModelUri sourceIdReadable }
      (Tuple result state :: Tuple (Either MultiplePerspectivesErrors (DomeinFile Readable)) PhaseTwoState) <-
        lift $ liftAff $ runPhaseTwo_' (traverseDomain unversionedCtxt) defaultDomeinFileRecord empty empty Nil
      case result of
        Left e -> pure $ Left e
        Right (DomeinFile dr'@{ id }) -> do
          dr''@{ referredModels } <- pure $ dr' { referredModels = (delete id state.referredModels) }
          -- We should load referred models if they are missing (but not the model we're compiling!).
          -- Throw an error if a referred model is not installed. It will show up in the arc feedback.
          installedModelCuids <- lift $ getinstalledModelCuids fromLocalModels
          -- At this point, the referredModels are qualified with a version. We should use the unversioned ModelUri 
          -- before making sure they are installed.
          for_ (over ModelUri unversionedModelUri <$> referredModels) (lift <<< (toStable installedModelCuids >=> retrieveDomeinFile))

          (x' :: Either MultiplePerspectivesErrors (Tuple (DomeinFileRecord Readable) StoredQueries)) <-
            lift $ phaseThree dr'' state.postponedStateQualifiedParts state.screens
          case x' of
            Left e -> pure $ Left e
            Right (Tuple correctedDFR invertedQueries) -> case identityDecisions correctedDFR annotations of
              Left identityErrors -> pure $ Left identityErrors
              Right decisions -> do
                -- Compute updated StableIdMapping (with cuids and individuals) in one call
                mapping2 <- UTN.updateStableMappingForModel dfid modelCuid correctedDFR mMapping decisions

                -- Run the type checker (NOTE: but a stub, right now).
                typeCheckErrors <- lift $ checkDomeinFile (DomeinFile correctedDFR)
                if null typeCheckErrors then do
                  -- Add the source and _id.
                  df <- pure $ DomeinFile correctedDFR
                    { arc = text
                    -- Notice that this is the UNVERSIONED id. It will be overwritten with the versioned id when uploading to the repository.
                    , _id = takeGuid $ unwrap id
                    }
                  -- Now replace the readable name given by the modeller with a cuid, in FQNs:
                  normalizedDf@(DomeinFile normalizedDfr) <- lift $ normalizeTypes df mapping2
                  let
                    dfWithDependencies = DomeinFile normalizedDfr
                      { modelDependencies = Just $ deriveModelDependencies referredModels normalizedDfr.referredModels }
                  stampedDf <- pure $ case mversion of
                    Nothing -> dfWithDependencies
                    Just version -> stampDomeinFileTypeVersion version dfWithDependencies

                  if saveInCache then void $ lift $ storeDomeinFileInCache (toStableModelUri id) stampedDf else pure unit

                  normalizedInvertedQueries <- lift $ normalizeInvertedQueries df mapping2 invertedQueries

                  pure $ Right $ Tuple stampedDf (Tuple normalizedInvertedQueries mapping2)
                else
                  pure $ Left typeCheckErrors
    else
      pure $ Left [ (DomeinFileIdIncompatible modelUriReadable sourceIdReadable pos pos) ]

  -- Validate the modeller's identity annotations and decide renames against the baseline mapping.
  identityDecisions :: DomeinFileRecord Readable -> Array IdentityAnnotationE -> Either (Array PerspectivesError) UTN.IdentityDecisions
  identityDecisions dfr annotations = do
    declared <- annotatedDeclarations dfr annotations
    case mMapping of
      Nothing -> case filter isPrevious declared of
        [] -> Right UTN.noIdentityDecisions
        previous -> Left $ previous <#> \a -> IdentityDecisionRequired
          "There is no previous identity mapping for this model, so `<previously: …>` cannot be confirmed. Remove the annotation if this is a new model."
          a.start
          a.end
      Just previous -> lmap (map \p -> IdentityDecisionRequired p.message p.start p.end)
        (decideIdentities (UTN.extractKeysFromDfr dfr) previous (unwrap dfr.id) declared (declarationPosition dfr))
    where
    isPrevious a = case a.annotation of
      PreviouslyNamed _ -> true
      NewIdentity -> false

  -- The model under construction itself is not remapped, only its dependencies.
  -- With this function we cover both cases: models in terms of Stable and in terms of Readable.
  toStable :: StableIdMappingForModel -> ModelUri Readable -> MonadPerspectives (ModelUri Stable)
  toStable m idfid@(ModelUri mUri) = case lookup (ModelUri mUri) m of
    Nothing -> pure $ toStableModelUri idfid
    Just (ModelUri s) -> pure $ (ModelUri s)

  testModelName :: String -> Boolean
  testModelName sourceIdReadable = case mMapping of
    Nothing -> true
    -- look up the context CUID
    Just m -> case idUriForContext m (ContextUri sourceIdReadable) of
      Nothing -> false
      Just s -> s == stableModelUri

-- | Attach each identity annotation to the declaration on its line with the annotated name.
annotatedDeclarations :: DomeinFileRecord Readable -> Array IdentityAnnotationE -> Either (Array PerspectivesError) (Array AnnotatedDeclaration)
annotatedDeclarations dfr annotations = case filter (isNothing <<< attach) annotations of
  [] -> Right $ annotations >>= (maybe [] pure <<< attach)
  unattached -> Left $ unattached <#> \a -> IdentityDecisionRequired
    "This identity annotation is not attached to the name of a context, role, property or view declaration."
    a.start
    a.end
  where
  declarations = declarationsOf dfr

  attach :: IdentityAnnotationE -> Maybe AnnotatedDeclaration
  attach a@{ declaration: ArcPosition { line } } =
    find
      ( \d -> lineOf d.pos == line &&
          (afterLastDollar d.fqn == a.name || (d.category == "context" && isModelUri a.name && unversionedModelUri a.name == d.fqn))
      )
      declarations <#> \d -> { category: d.category, fqn: d.fqn, annotation: a.annotation, start: a.start, end: a.end }

  lineOf (ArcPosition p) = p.line

declarationsOf :: DomeinFileRecord Readable -> Array { category :: String, fqn :: String, pos :: ArcPosition }
declarationsOf dfr =
  (OBJ.values dfr.contexts <#> \(Context r) -> { category: "context", fqn: unwrap r.id, pos: r.pos })
    <> (OBJ.values dfr.enumeratedRoles <#> \(EnumeratedRole r) -> { category: "role", fqn: unwrap r.id, pos: r.pos })
    <> (OBJ.values dfr.calculatedRoles <#> \(CalculatedRole r) -> { category: "role", fqn: unwrap r.id, pos: r.pos })
    <> (OBJ.values dfr.enumeratedProperties <#> \(EnumeratedProperty r) -> { category: "property", fqn: unwrap r.id, pos: r.pos })
    <> (OBJ.values dfr.calculatedProperties <#> \(CalculatedProperty r) -> { category: "property", fqn: unwrap r.id, pos: r.pos })
    <> (OBJ.values dfr.views <#> \(View r) -> { category: "view", fqn: unwrap r.id, pos: r.pos })

-- | The declared position of a current type, or of the model itself.
declarationPosition :: DomeinFileRecord Readable -> String -> ArcPosition
declarationPosition dfr =
  let
    positions :: Object ArcPosition
    positions = OBJ.fromFoldable (declarationsOf dfr <#> \d -> Tuple d.fqn d.pos)
    modelPosition = maybe (ArcPosition { line: 1, column: 1 }) identity' (OBJ.lookup (unwrap dfr.id) positions)
  in
    \fqn -> maybe modelPosition identity' (OBJ.lookup fqn positions)
  where
  identity' p = p

afterLastDollar :: String -> String
afterLastDollar s = maybe s (\i -> drop (i + 1) s) (lastIndexOf (Pattern "$") s)

type ArcSource = String
type CrlSource = String

parseError2PerspectivesError :: ParseError -> PerspectivesError
parseError2PerspectivesError (ParseError message pos) = ParserError message (position2ArcPosition pos) (position2ArcPosition pos)

-- | Strips all trailing whitespace and replaces it with a single newline, so the parser
-- | (which requires exactly one trailing newline and no trailing blank lines) always succeeds.
normalizeTrailingWhitespace :: String -> String
normalizeTrailingWhitespace s = Regex.replace trailingWhitespaceRegex "" s <> "\n"

trailingWhitespaceRegex :: Regex.Regex
trailingWhitespaceRegex = unsafeRegex "\\s+$" noFlags
