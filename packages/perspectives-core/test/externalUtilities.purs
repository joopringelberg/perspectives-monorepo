module Test.Perspectives.ExternalUtilities where

import Prelude

import Control.Monad.Free (Free)
import Data.Either (Either(..))
import Control.Monad.Error.Class (try)
import Data.Tuple (Tuple(..))
import Data.Newtype (unwrap)
import Foreign.Object as Object
import Effect (Effect)
import Parsing (ParseError)
import Perspectives.Extern.Utilities (applyModelVersions, nextRank, rankBetween, rolesOfSameType)
import Perspectives.CoreTypes (runMonadPerspectivesQuery)
import Perspectives.ContextAndRole (defaultContextRecord, defaultRolRecord)
import Perspectives.InstanceRepresentation (PerspectContext(..), PerspectRol(..))
import Perspectives.Representation.Class.Cacheable (cacheEntity)
import Perspectives.Representation.InstanceIdentifiers (RoleInstance(..), ContextInstance(..))
import Perspectives.Representation.TypeIdentifiers (EnumeratedRoleType(..))
import Test.Perspectives.Utils (runP)
import Perspectives.Parsing.Arc (domain)
import Perspectives.Parsing.Arc.AST (ContextE)
import Perspectives.Parsing.Arc.IndentParser (runIndentParser)
import Test.Unit (TestF, suite, test)
import Test.Unit.Assert as Assert
import Test.Unit.Main (runTest)

theSuite :: Free TestF Unit
theSuite = suite "External Utilities" do
  test "rank external functions accept empty boundaries and reject invalid or relational bounds" do
    result <- runP do
      let origin = RoleInstance "rank-origin"
      Tuple initial _ <- runMonadPerspectivesQuery origin (nextRank [])
      Tuple middle _ <- runMonadPerspectivesQuery origin (rankBetween [ "U" ] [ "UU" ])
      invalid <- try $ runMonadPerspectivesQuery origin (rankBetween [ "U" ] [ "U" ])
      multiple <- try $ runMonadPerspectivesQuery origin (nextRank [ "U", "V" ])
      pure { initial, middle, invalid, multiple }
    Assert.equal [ "U" ] result.initial
    Assert.assert "The generated rank must lie between the supplied bounds" $
      case result.middle of
        [ value ] -> "U" < value && value < "UU"
        _ -> false
    Assert.assert "Invalid boundaries must fail" $ case result.invalid of
      Left _ -> true
      _ -> false
    Assert.assert "Relational boundaries must fail" $ case result.multiple of
      Left _ -> true
      _ -> false

  test "RolesOfSameType collects only siblings of the query origin's concrete role type" do
    result <- runP do
      let
        origin = RoleInstance "rank-origin"
        sibling = RoleInstance "rank-sibling"
        other = RoleInstance "rank-other"
        cid = ContextInstance "rank-context"
        role = EnumeratedRoleType "model://example.org#Ranks$Items"
        otherRole = EnumeratedRoleType "model://example.org#Ranks$OtherItems"
      void $ cacheEntity cid $ PerspectContext defaultContextRecord
        { id = cid, rolInContext = Object.fromFoldable [ Tuple (unwrap role) [ origin, sibling ], Tuple (unwrap otherRole) [ other ] ] }
      void $ cacheEntity origin $ PerspectRol defaultRolRecord { id = origin, context = cid, pspType = role }
      Tuple siblings _ <- runMonadPerspectivesQuery origin rolesOfSameType
      pure siblings
    Assert.equal [ RoleInstance "rank-origin", RoleInstance "rank-sibling" ] result

  test "applies versions to matching domain and import declarations" do
    let
      source = "domain model://perspectives.domains#CouchdbManagement@12.4\n  use cdb for model://perspectives.domains#Couchdb\n  use acc for model://perspectives.domains#BodiesWithAccounts\n\n  -- model://perspectives.domains#Couchdb"
      expected = "domain model://perspectives.domains#CouchdbManagement@12.5\n  use cdb for model://perspectives.domains#Couchdb@4.0\n  use acc for model://perspectives.domains#BodiesWithAccounts\n\n  -- model://perspectives.domains#Couchdb"
    Assert.equal expected $ applyModelVersions " CouchdbManagement = 12.5 ; Couchdb=4.0 " source

  test "updates every matching import and lets the last assignment win" do
    let
      source = "domain model://joopringelberg.nl#RebootUniverse@1.0\n  use cdb for model://perspectives.domains#Couchdb@3.0\n  use legacy for model://example.com#Couchdb"
      expected = "domain model://joopringelberg.nl#RebootUniverse@1.1\n  use cdb for model://perspectives.domains#Couchdb@4.1\n  use legacy for model://example.com#Couchdb@4.1"
    Assert.equal expected $ applyModelVersions "RebootUniverse=1.1; Couchdb=4.0; invalid; Couchdb=4.1" source

  test "parses versioned imports followed by a comment" do
    let
      source = "-- Copyright\n\n-- PDRDEPENDENCY\ndomain model://perspectives.domains#System@7.0\n  use sys for model://perspectives.domains#System\n  use cdb for model://perspectives.domains#Couchdb\n  use ser for model://perspectives.domains#Serialise\n  use sensor for model://perspectives.domains#Sensor\n  use util for model://perspectives.domains#Utilities\n\n  -- model:System is booted in a unique way.\n"
      versionedSource = applyModelVersions "Couchdb=4.0; Serialise=3.0; Sensor=3.0; Utilities=3.0" source
    (result :: Either ParseError ContextE) <- runIndentParser versionedSource domain
    case result of
      Left parseError -> Assert.assert (show parseError) false
      Right _ -> pure unit

main :: Effect Unit
main = runTest theSuite