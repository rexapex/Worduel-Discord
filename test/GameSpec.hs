{-# LANGUAGE OverloadedStrings #-}

module GameSpec where

import Test.Hspec
import Discord.Internal.Types.Prelude
import Game

spec :: IO ()
spec = hspec $ do
    describe "Game" $ do
        it "generates colour hints" $ do
            let player1 = Player { playerUserId = UserId Foo
                , playerHiddenWord = "apple" }
            ()
            --let player2 = Player
            --    { playerUserId = Foo
            --    , playerHiddenWord = "grape"}
            --let dummyStoredMsg = StoredMessage
            --    { storedChannelId = Foo
            --    , storedMessageId = Foo }
            --let game = createGame player1 player2 dummyStoredMsg 

            --genColourHints game "panes"
            --    `shouldBe`
            --        []

