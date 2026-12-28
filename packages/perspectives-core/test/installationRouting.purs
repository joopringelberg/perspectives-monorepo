-- SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
-- SPDX-License-Identifier: GPL-3.0-or-later

module Test.InstallationRouting where

import Prelude

import Effect (Effect)
import Test.PDRInstance (testBrokerService, testPouchdbUser)
import Test.Unit (suite, test)
import Test.Unit.Assert (assert, equal)
import Test.Unit.Main (runTest)

main :: Effect Unit
main = runTest do
  suite "Installation routing scaffold" do
    test "installations of one user share a topic but use separate queues" do
      let
        laptop = testPouchdbUser "alice"
        phone = laptop { systemIdentifier = "alice_phone" }
        anotherUser = testPouchdbUser "bob"
        laptopBroker = testBrokerService laptop
        phoneBroker = testBrokerService phone
      equal laptopBroker.topic phoneBroker.topic
      assert "Each installation must have a distinct queue" $
        laptopBroker.queueId /= phoneBroker.queueId
      assert "Different users must have distinct topics" $
        laptopBroker.topic /= (testBrokerService anotherUser).topic
