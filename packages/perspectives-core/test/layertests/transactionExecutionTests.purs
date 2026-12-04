module Test.TransactionExecutionTests where

import Prelude

import Data.Time.Duration (Milliseconds(..))

import Data.Either (Either(..))
import Data.Foldable (for_)
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Aff (launchAff_)
import Effect.Class (liftEffect)
import Perspectives.CoreTypes (LogLevel(..), LogTopic(..))
import Test.SinglePDRScaffold (ModelTest, SinglePDRModelConfiguration, SinglePDRResults, LogConfiguration, TestModelLoadMethod(..), emptyLogConfiguration, getSinglePDRResults)
import Test.StateEvaluation (stateEvaluationSuite)
import Test.Unit (TestSuite, suite, test)
import Test.Unit.Assert (assert)
import Test.Unit.Main (runTest)

main :: Effect Unit
main = launchAff_ do
  results <- getSinglePDRResults transactionExecutionTestModelConfiguration
  liftEffect $ runTest do
    transactionExecutionSuite results

transactionExecutionSuite :: SinglePDRResults -> TestSuite
transactionExecutionSuite results =
  suite "Transaction execution tests" do
    stateEvaluationSuite
    for_ results \result -> case result of
      Right { testName, testSucceeded } ->
        test (testName <> " should succeed") do
          assert ("Test '" <> testName <> "' should succeed") testSucceeded
      Left { testName, err } ->
        test ("test '" <> testName <> "' failed with error") do
          assert ("Test should succeed, but got error: " <> show err) false

transactionExecutionTestModelConfiguration :: SinglePDRModelConfiguration
transactionExecutionTestModelConfiguration =
  { suiteName: "Transaction execution tests"
  , snapshotDirectory: transactionExecutionSnapshotDirectory
  , outputSnapshotDirectory: Nothing
  , testModel: transactionExecutionTestModel
  , testModelLoadMethods: [ uninstallTargetLoadMethod, LoadModelFromRepository { modelUri: transactionExecutionTestModel } ]
  , indexedTestContext: transactionExecutionIndexedTestContext
  , testAppManager: transactionExecutionTestAppManager
  , testsType: transactionExecutionTestsType
  , testSucceededProperty: transactionExecutionTestSucceededProperty
  , testNameProperty: transactionExecutionTestNameProperty
  , testTimeLimit: Milliseconds 30000.0
  , setupLogConfiguration:
      { pdr:
          [ { topic: TEST, logLevel: Debug }
          -- , { topic: RESOURCE, logLevel: Trace }
          -- , { topic: STATE, logLevel: Trace }
          ]
      }
  , tests: transactionExecutionTests
  }

transactionExecutionCompileTestModelConfiguration :: SinglePDRModelConfiguration
transactionExecutionCompileTestModelConfiguration =
  transactionExecutionTestModelConfiguration
    { suiteName = "Transaction execution tests (compile)"
    , testModelLoadMethods =
        [ uninstallTargetLoadMethod
        , CompileModelFromSource
            { modelUri: transactionExecutionTestModel
            , sourcePath: "src/model/testmodels/transactionExecutionTests@1.0.arc"
            , modelUriReadable: "model://joopringelberg.nl#TransactionExecutionTests@1.0"
            , basedOnVersion: Nothing
            }
        ]
    }

-- | The model that test T27 removes. It is compiled from source, so it need not be published.
-- | T27 refers to it by this Stable model URI.
uninstallTargetLoadMethod :: TestModelLoadMethod
uninstallTargetLoadMethod = CompileModelFromSource
  { modelUri: "model://joopringelberg.nl#ms9lflili1@1.0"
  , sourcePath: "src/model/testmodels/uninstallTarget@1.0.arc"
  , modelUriReadable: "model://joopringelberg.nl#UninstallTarget@1.0"
  , basedOnVersion: Nothing
  }

transactionExecutionTestModel :: String
-- transactionExecutionTestModel = "model://joopringelberg.nl#TransactionExecutionTests@1.0"
transactionExecutionTestModel = "model://joopringelberg.nl#eqcwpoi6u6@1.0"

transactionExecutionIndexedTestContext :: String
transactionExecutionIndexedTestContext = "model://joopringelberg.nl#TransactionExecutionTests$TransactionExecutionTestsApp"

transactionExecutionTestAppManager :: String
transactionExecutionTestAppManager = "model://joopringelberg.nl#TransactionExecutionTests$TestApp$Manager"

transactionExecutionTestsType :: String
transactionExecutionTestsType = "model://joopringelberg.nl#TransactionExecutionTests$TestApp$Tests"

transactionExecutionTestSucceededProperty :: String
transactionExecutionTestSucceededProperty = "model://joopringelberg.nl#TransactionExecutionTests$Test$External$TestSucceeded"

transactionExecutionTestNameProperty :: String
transactionExecutionTestNameProperty = "model://joopringelberg.nl#TransactionExecutionTests$Test$External$TestName"

transactionExecutionSnapshotDirectory :: String
transactionExecutionSnapshotDirectory = "test/pdr-snapshot/newdeltas/alice"

transactionExecutionTests :: Array ModelTest
transactionExecutionTests =
  [ { testContextTypeName: "model://joopringelberg.nl#TransactionExecutionTests$T01", logConfiguration: emptyLogConfiguration }
  , { testContextTypeName: "model://joopringelberg.nl#TransactionExecutionTests$T02", logConfiguration: emptyLogConfiguration }
  , { testContextTypeName: "model://joopringelberg.nl#TransactionExecutionTests$T03", logConfiguration: emptyLogConfiguration }
  , { testContextTypeName: "model://joopringelberg.nl#TransactionExecutionTests$T04", logConfiguration: emptyLogConfiguration }
  , { testContextTypeName: "model://joopringelberg.nl#TransactionExecutionTests$T05", logConfiguration: emptyLogConfiguration }
  , { testContextTypeName: "model://joopringelberg.nl#TransactionExecutionTests$T07", logConfiguration: emptyLogConfiguration }
  , { testContextTypeName: "model://joopringelberg.nl#TransactionExecutionTests$T08", logConfiguration: emptyLogConfiguration }
  , { testContextTypeName: "model://joopringelberg.nl#TransactionExecutionTests$T08a", logConfiguration: emptyLogConfiguration }
  , { testContextTypeName: "model://joopringelberg.nl#TransactionExecutionTests$T09", logConfiguration: emptyLogConfiguration }
  , { testContextTypeName: "model://joopringelberg.nl#TransactionExecutionTests$T10", logConfiguration: emptyLogConfiguration }
  , { testContextTypeName: "model://joopringelberg.nl#TransactionExecutionTests$T12", logConfiguration: emptyLogConfiguration }
  , { testContextTypeName: "model://joopringelberg.nl#TransactionExecutionTests$T13", logConfiguration: emptyLogConfiguration }
  , { testContextTypeName: "model://joopringelberg.nl#TransactionExecutionTests$T14", logConfiguration: emptyLogConfiguration }
  , { testContextTypeName: "model://joopringelberg.nl#TransactionExecutionTests$T15", logConfiguration: emptyLogConfiguration }
  , { testContextTypeName: "model://joopringelberg.nl#TransactionExecutionTests$T16", logConfiguration: emptyLogConfiguration }
  , { testContextTypeName: "model://joopringelberg.nl#TransactionExecutionTests$T17", logConfiguration: emptyLogConfiguration }
  , { testContextTypeName: "model://joopringelberg.nl#TransactionExecutionTests$T18", logConfiguration: emptyLogConfiguration }
  , { testContextTypeName: "model://joopringelberg.nl#TransactionExecutionTests$T19", logConfiguration: emptyLogConfiguration }
  , { testContextTypeName: "model://joopringelberg.nl#TransactionExecutionTests$T20", logConfiguration: emptyLogConfiguration }
  , { testContextTypeName: "model://joopringelberg.nl#TransactionExecutionTests$T21", logConfiguration: emptyLogConfiguration }
  , { testContextTypeName: "model://joopringelberg.nl#TransactionExecutionTests$T22", logConfiguration: emptyLogConfiguration }
  , { testContextTypeName: "model://joopringelberg.nl#TransactionExecutionTests$T23", logConfiguration: emptyLogConfiguration }
  , { testContextTypeName: "model://joopringelberg.nl#TransactionExecutionTests$RoleRemoveReordering", logConfiguration: emptyLogConfiguration }
  , { testContextTypeName: "model://joopringelberg.nl#TransactionExecutionTests$T26", logConfiguration: emptyLogConfiguration }
  , { testContextTypeName: "model://joopringelberg.nl#TransactionExecutionTests$T27", logConfiguration: emptyLogConfiguration }
  , { testContextTypeName: "model://joopringelberg.nl#TransactionExecutionTests$T28", logConfiguration: emptyLogConfiguration }
  ]

debugConfiguration :: LogConfiguration
debugConfiguration =
  { pdr:
      [
        -- { topic: TEST, logLevel: Trace }
        { topic: RESOURCE, logLevel: Trace }
      , { topic: STATE, logLevel: Trace }
      -- , { topic: INSTALL, logLevel: Trace }
      ]
  }
