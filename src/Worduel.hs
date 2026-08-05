{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE LambdaCase #-}

module Worduel (worduel) where

import Helpers
import Game

import System.Random (randomRIO)

import qualified Data.Text as T
import Data.Text (Text)
import qualified Data.Text.IO as TIO
import Control.Monad (forM_, void, replicateM, when)
import Control.Monad.Catch (try, SomeException)
import Control.Monad.IO.Class
import Control.Concurrent.MVar
import Data.List (find, deleteBy)
import qualified Data.Map.Strict as M
import Data.Foldable (for_)
import Data.Traversable (for)
import Data.Maybe (catMaybes, fromMaybe)

import Discord
import Discord.Types
import Discord.Interactions
import qualified Discord.Requests as R
import Discord.Requests (MessageDetailedOpts(MessageDetailedOpts))
import WordList (targetWords)
import qualified Discord.Interactions as R

type Games = MVar (M.Map UserId (MVar Game))

worduel :: IO ()
worduel = do
    echo "Worduel!"

    tok <- getToken
    maybeGuildId <- getGuildId

    games <- newMVar M.empty :: IO Games

    -- Open ghci and run  [[ :info RunDiscordOpts ]] to see available fields
    err <- runDiscord $ def { discordToken = tok
                            , discordOnEvent = onDiscordEvent games maybeGuildId
                            }
    TIO.putStrLn err

    return ()

data SlashCommand = SlashCommand
    { name :: Text
    , registration :: Maybe CreateApplicationCommand
    , handler :: Interaction -> Games -> Maybe OptionsData -> DiscordHandler ()
    }

mySlashCommands :: [SlashCommand]
mySlashCommands = [challenge]

challenge :: SlashCommand
challenge = SlashCommand
    { name = "challenge"
    , registration = Just R.CreateApplicationCommandChatInput
        { createName = "challenge"
        , createLocalizedName = Nothing
        , createDescription = "Challenge player to a game of Worduel"
        , createLocalizedDescription = Nothing
        , createOptions = Just $ R.OptionsValues
            [ R.OptionValueUser
                { optionValueName = "player"
                , optionValueLocalizedName = Nothing
                , optionValueDescription = "Player to challenge"
                , optionValueLocalizedDescription = Nothing
                , optionValueRequired = True } 
            ]
        , createDefaultMemberPermissions = Nothing
        , createDMPermission = Nothing
        }
    , handler = \intr games maybeOptions -> do
        let MemberOrUser memberOrUser = interactionUser intr
        let senderId = case memberOrUser  of
                           Left m  -> userId <$> memberUser m
                           Right u -> Just $ userId u
        let guildId = interactionGuildId intr

        case (senderId, maybeOptions) of
                (Just sid, Just (OptionsDataValues values)) -> do
                    let maybePlayerOption = find(\optionDataValue -> (optionDataValueName optionDataValue) == "player") values
                    for_ maybePlayerOption $ \playerOption -> do
                        let opponentId = optionDataValueUser playerOption
                        maybeGameVar <- tryAddGameToMap games [sid, opponentId]
                        case maybeGameVar of
                            Left  err     -> do
                                                echo $ "Failed to initialise game, " <> err
                                                void . restCall $ R.CreateInteractionResponse
                                                    (interactionId intr)
                                                    (interactionToken intr)
                                                    (interactionResponseBasic err)
                            Right gameVar -> do
                                result <- createChallengeMsg intr sid opponentId guildId gameVar
                                case result of
                                    Left err -> do
                                        liftIO $ modifyMVar_ games $ \gameMap -> do
                                            case M.lookup sid gameMap of
                                                Just gameVar -> do
                                                    game <- readMVar gameVar
                                                    return $ foldr (\p -> M.delete (playerUserId p)) gameMap (gamePlayers game)
                                                Nothing -> return gameMap
                                    Right _ -> return ()
                _ -> echo "Failed to create game, missing sender ID and/or required msg options"
    }
    where
        tryAddGameToMap :: Games -> [UserId] -> DiscordHandler (Either Text (MVar Game))
        tryAddGameToMap _ [] = return $ Left "No players - You should not be seeing this!"
        tryAddGameToMap games userIds@[senderId, opponentId] = do
            maybeBot <- restCall R.GetCurrentUser
            case maybeBot of
                Left _ -> return $ Left "Bot couldn't be retrived - You should not be seeing this!"
                Right bot -> do
                    if senderId /= opponentId && opponentId /= userId bot then do
                        liftIO $ modifyMVar games $ \gameMap -> do
                            case (M.lookup senderId gameMap, M.lookup opponentId gameMap) of
                                (Just _, _) -> return (gameMap, Left "You are already in a game or have been challenged")
                                (_, Just _) -> return (gameMap, Left "You're opponent is already in a game or has been challenged")
                                _           -> do
                                    let game = Game { gameState = CreatingGame }
                                    gameVar <- newMVar game
                                    return (foldr (\uid -> M.insert uid gameVar) gameMap userIds, Right gameVar)
                    else return $ Left "Invalid opponent"

createChallengeMsg :: Interaction -> UserId -> UserId -> Maybe GuildId -> MVar Game -> DiscordHandler (Either Text ())
createChallengeMsg intr senderId opponentId guildId gameVar = do
    result <- restCall $ R.CreateInteractionResponse
            (interactionId intr)
            (interactionToken intr)
            (interactionResponseBasic $ "<@" <> showT opponentId <> ">, <@" <> showT senderId <> "> challenged you to a game of Worduel")
    case result of
        Right _ -> do
            -- Fetch the original interaction response message
            msgResult <- restCall $ R.GetOriginalInteractionResponse (interactionApplicationId intr) (interactionToken intr)
            case msgResult of
                Right msg -> do
                    let msgId = messageId msg
                    let channelId = messageChannelId msg

                    senderName   <- requestPlayerName senderId guildId
                    opponentName <- requestPlayerName opponentId guildId

                    let player1 = Player { playerUserId = senderId, playerName = senderName, playerHiddenWord = "" }
                    let player2 = Player { playerUserId = opponentId, playerName = opponentName, playerHiddenWord = "" }
                    let newGame = createGame player1 player2 (StoredMessage channelId msgId)

                    liftIO $ modifyMVar_ gameVar (\_ -> return newGame)

                    -- Send accept & decline reactions to the message
                    sendReaction channelId msgId ":white_check_mark:"
                    sendReaction channelId msgId ":x:"

                    return $ Right ()
                Left err -> do
                    let errMsg = "Failed to fetch original message"
                    echo $ errMsg <> ": " <> showT err
                    return $ Left errMsg
        Left err -> do
            let errMsg = "Failed to send challenge msg response"
            echo $ errMsg <> ": " <> showT err
            return $ Left errMsg

createGuessThread :: ChannelId -> UserId -> UserId -> DiscordHandler ChannelId
createGuessThread cid playerId1 playerId2 = do
    startThreadResult <- restCall $
        R.StartThreadNoMessage cid R.StartThreadNoMessageOpts
        { R.startThreadNoMessageBaseOpts = R.StartThreadOpts
            { R.startThreadName = "Worduel Guess Thread"
            , R.startThreadAutoArchive = Just 60 -- 60 minutes
            , R.startThreadRateLimit = Nothing }
        , R.startThreadNoMessageType = 11
        , R.startThreadNoMessageInvitable = Just False }
    case startThreadResult of
        Right thread -> do
            msgResult <- restCall $ R.CreateMessage (channelId thread) ("<@" <> showT playerId1 <> "> (**left**) vs <@" <> showT playerId2 <> "> (**right**)\nCheck DMs for your hidden word, guess your opponent's to win!")
            case msgResult of
                Right _  -> return $ channelId thread
                Left err -> echo ("Failed to start thread in channel " <> showT cid <> ", " <> showT err) >> return cid
        Left err -> echo ("Failed to send message to channel " <> showT cid <> ", " <> showT err) >> return cid

requestFallbackPlayerName :: UserId -> DiscordHandler Text
requestFallbackPlayerName userId = do
    result <- restCall $ R.GetUser userId
    case result of
        Right user -> return $ fromMaybe (userName user) (userGlobalName user)
        Left _     -> do
            echo "Failed to get user name"
            return "UNKNOWN"

requestPlayerName :: UserId -> Maybe GuildId -> DiscordHandler Text
requestPlayerName userId Nothing = requestFallbackPlayerName userId
requestPlayerName userId (Just guildId) = do
    result <- restCall $ R.GetGuildMember guildId userId
    case result of 
        Right member -> do
            let maybeNickname = memberNick member
            case maybeNickname of
                Just nickname -> return nickname
                Nothing       -> requestFallbackPlayerName userId
        Left _ -> requestFallbackPlayerName userId

sendPlayerNamesMsg :: ChannelId -> Text -> Text -> DiscordHandler (Maybe StoredMessage)
sendPlayerNamesMsg cid name1 name2 =
    let
        truncOrPad = T.take 30 . (<> T.replicate 30 (T.singleton ' '))
    in do
        let txt = "`" <> truncOrPad name1 <> "`          `" <> truncOrPad name2 <> "`"

        msgResult <- restCall $ R.CreateMessage cid txt
        case msgResult of
            Right msg -> return $ Just (StoredMessage cid (messageId msg))
            Left err -> do
                echo $ "Failed to send player names message to channel " <> showT cid <> ", " <> showT err
                return Nothing

sendInitialRowMsg :: ChannelId -> DiscordHandler (Maybe StoredMessage)
sendInitialRowMsg cid = do
    msgResult <- restCall $ R.CreateMessage cid ":black_large_square: :black_large_square: :black_large_square: :black_large_square: :black_large_square:          :black_large_square: :black_large_square: :black_large_square: :black_large_square: :black_large_square:"
    case msgResult of
        Right msg -> return $ Just (StoredMessage cid (messageId msg))
        Left err  -> do
            echo $ "Failed to send initial row message to channel " <> showT cid <> ", " <> showT err
            return Nothing

updateRowWithGuess :: Game -> StoredMessage -> Text -> DiscordHandler ()
updateRowWithGuess game msg txt = do
    _ <- editMsg msg $ genColourHints game txt
    return ()

updateRowWithTarget :: Game -> StoredMessage -> DiscordHandler ()
updateRowWithTarget Game { gameState = state } msg = do
    case gameStateCurrentPlayer state of
        0 -> editMsg msg ":black_large_square: :black_large_square: :black_large_square: :black_large_square: :black_large_square:          <a:target_square_1:1512552920586129650> <a:target_square_1:1512552920586129650> <a:target_square_1:1512552920586129650> <a:target_square_1:1512552920586129650> <a:target_square_1:1512552920586129650>"
        1 -> editMsg msg "<a:target_square_1:1512552920586129650> <a:target_square_1:1512552920586129650> <a:target_square_1:1512552920586129650> <a:target_square_1:1512552920586129650> <a:target_square_1:1512552920586129650>          :black_large_square: :black_large_square: :black_large_square: :black_large_square: :black_large_square:"
    return ()

editMsg :: StoredMessage -> Text -> DiscordHandler StoredMessage
editMsg msg txt = do
    msgResult <- restCall $ R.EditMessage (storedChannelId msg, storedMessageId msg) (MessageDetailedOpts
        { R.messageDetailedContent = txt
        , R.messageDetailedTTS = False
        , R.messageDetailedEmbeds = Nothing
        , R.messageDetailedFile = Nothing
        , R.messageDetailedAllowedMentions = Nothing
        , R.messageDetailedReference = Nothing
        , R.messageDetailedComponents = Nothing
        , R.messageDetailedStickerIds = Nothing })
    case msgResult of
        Right _ -> echo $ "Successfully edited message" <> showT msg
        Left err -> echo $ "Failed to edit message " <> showT msg <> ", " <> showT err
    return msg

sendDM :: UserId -> Text -> DiscordHandler ()
sendDM uid txt = do
    dmResult <- restCall $ R.CreateDM uid
    case dmResult of
        Right channel -> do
            void . restCall $ R.CreateMessage (channelId channel) txt
        Left err      -> echo $ "Failed to create DM to send msg " <> showT txt <> ", " <> showT err

sendReaction :: ChannelId -> MessageId -> Text -> DiscordHandler ()
sendReaction cid mid txt = do
    void . restCall $ R.CreateReaction (cid, mid) txt

onDiscordEvent :: Games -> Maybe GuildId -> Event -> DiscordHandler ()
onDiscordEvent games guildId event = case event of
    Ready _ _ _ _ _ _ (PartialApplication appId _) -> runEventHandler $ onReady appId guildId
    InteractionCreate intr                         -> runEventHandler $ onInteractionCreate intr games
    MessageCreate msg                              -> runEventHandler $ onMessageCreate msg games
    MessageReactionAdd reaction                    -> runEventHandler $ onMessageReactionAdd reaction games
    _                                              -> return ()

runEventHandler :: DiscordHandler () -> DiscordHandler ()
runEventHandler action = do
    result <- try action :: DiscordHandler (Either SomeException ())
    case result of
        Left e -> echo $ "Event Handler Exception: " <> showT e
        Right h -> pure h

onReady :: ApplicationId -> Maybe GuildId -> DiscordHandler ()
onReady appId maybeGuildId = do
    echo "Bot ready!"

    mapM tryRegisteringGlobal mySlashCommands

    case maybeGuildId of
        Just guildId -> do
            appCmdRegistrations <- mapM (tryRegistering guildId) mySlashCommands

            case sequence appCmdRegistrations of
                Left err ->
                    echo $ "Failed to register some commands: " <> showT err
                Right cmds -> do
                    echo $ "Registered " <> showT (length cmds) <> " command(s)"
                    unregisterOutdatedCommands guildId cmds
        Nothing -> echo "Not registering guild commands, no guild id given"

    return ()

    where
        tryRegisteringGlobal cmd = case registration cmd of
            Just reg -> restCall $ R.CreateGlobalApplicationCommand appId reg
            Nothing  -> pure . Left $ RestCallErrorCode 0 "" ""

        tryRegistering guildId cmd = case registration cmd of
            Just reg -> restCall $ R.CreateGuildApplicationCommand appId guildId reg
            Nothing  -> pure . Left $ RestCallErrorCode 0 "" ""

        unregisterOutdatedCommands guildId validCmds = do
            registered <- restCall $ R.GetGuildApplicationCommands appId guildId
            case registered of
                Left err ->
                    echo $ "Failed to get registered slash commands: " <> showT err
                Right cmds ->
                    let validIds = map applicationCommandId validCmds
                        outdatedIds = filter (`notElem` validIds) . map applicationCommandId $ cmds
                    in
                        forM_ outdatedIds $ restCall . R.DeleteGuildApplicationCommand appId guildId

onInteractionCreate :: Interaction -> Games -> DiscordHandler ()
onInteractionCreate intr games = case intr of
    cmd@InteractionApplicationCommand { applicationCommandData = input } ->
        case find (\c -> applicationCommandDataName input == name c) mySlashCommands of
            Just found -> handler found cmd games (optionsData input)
            Nothing    -> echo "Unknown slash command (registrations out of date?)"
    _ -> return ()

data UpdateGameResult = GuesserWon Game StoredMessage
                      | GuesserLost Game StoredMessage
                      | TurnLimitExceeded Game StoredMessage
                      | GameContinues Game StoredMessage
                      | InvalidGuess
                      | InvalidGameState GameState
                      | InvalidGame

onMessageCreate :: Message -> Games -> DiscordHandler ()
onMessageCreate msg games = do
    let txt = T.toLower $ messageContent msg
    let uid = userId $ messageAuthor msg

    -- Update the game and generate a discord action
    result <- liftIO $ updateGame msg games uid txt

    -- Update the board
    case result of
        GuesserWon game storedMsg -> do
            updateRowWithGuess game storedMsg txt
            sendReaction (messageChannelId msg) (messageId msg) ":partying_face:"
            sendWinnerMsg (messageChannelId msg) (messageAuthor msg) " has won the duel!"
            mapM_ (\p -> sendWordRevealMsg (messageChannelId msg) p) (gamePlayers game)
        GuesserLost game storedMsg -> do
            updateRowWithGuess game storedMsg txt
            sendReaction (messageChannelId msg) (messageId msg) ":sob:"
            sendWinnerMsg (messageChannelId msg) (messageAuthor msg) " guessed their own word!"
            mapM_ (\p -> sendWordRevealMsg (messageChannelId msg) p) (gamePlayers game)
        TurnLimitExceeded game storedMsg -> do
            updateRowWithGuess game storedMsg txt
            sendReaction (messageChannelId msg) (messageId msg) ":thumbsdown:"
            sendWinnerMsg (messageChannelId msg) (messageAuthor msg) " failed to guess correctly, game ends in a draw!"
            mapM_ (\p -> sendWordRevealMsg (messageChannelId msg) p) (gamePlayers game)
        GameContinues game storedMsg -> do
            updateRowWithGuess game storedMsg txt
            sendReaction (messageChannelId msg) (messageId msg) ":white_check_mark:"
            let p = getPlayerByIndex game (gameStateCurrentPlayer (gameState game))
            void . restCall $ R.CreateMessage (messageChannelId msg) ("<@" <> showT (playerUserId p) <> ">'s turn")
            -- TODO - This is a race condition with updateRowWithGuess
            -- Add the target squares to the last player's column
            --for_ (getCurrentTurnMsg game) $ \storedMsg -> do
            --    updateRowWithTarget game storedMsg
        InvalidGuess -> do
            sendReaction (messageChannelId msg) (messageId msg) ":x:"
        InvalidGameState state -> do
            echo $ "Failed to update game, game state is invalid: " <> showT state
        InvalidGame -> do
            echo "Failed to update game, game is invalid"
    where
        sendWinnerMsg :: ChannelId -> User -> Text -> DiscordHandler ()
        sendWinnerMsg cid winner txt = void . restCall $ R.CreateMessage cid ("<@" <> showT (userId winner) <> ">" <> txt)

        sendWordRevealMsg :: ChannelId -> Player -> DiscordHandler ()
        sendWordRevealMsg cid p = void . restCall $ R.CreateMessage cid ("<@" <> showT (playerUserId p) <> ">'s word was **" <> (playerHiddenWord p) <> "**")

        updateGame :: Message -> Games -> UserId -> Text -> IO UpdateGameResult
        updateGame msg games uid txt = modifyMVar games $ \gameMap -> do
            let maybeGameVar = M.lookup uid gameMap
            case maybeGameVar of
                Just gameVar -> do
                    modifyMVar gameVar $ \game -> do
                        --echo $ "Current Turn: " <> showT game
                        if gameIsInGame game then do
                            let maybeUpdatedGame = processPlayerAction game (messageChannelId msg) uid txt
                            case maybeUpdatedGame of
                                Just updatedGame -> do
                                    --echo $ "Current Turn after Update: " <> showT updatedGame
                                    case getCurrentTurnMsg game of
                                        Just storedMsg -> do
                                            -- First, check if the guess matches the opponent's hidden word
                                            if txt == (playerHiddenWord $ getOpponent game) then do
                                                let updatedGameMap = foldr (\p -> M.delete (playerUserId p)) gameMap (gamePlayers game)
                                                echo "Guesser Wins!"
                                                return (game, (updatedGameMap, GuesserWon game storedMsg))
                                            -- Second, check if the guess matches the current player's hidden word
                                            else if Just txt == (playerHiddenWord <$> getPlayerById game uid) then do
                                                let updatedGameMap = foldr (\p -> M.delete (playerUserId p)) gameMap (gamePlayers game)
                                                echo "Opponent Wins!"
                                                return (game, (updatedGameMap, GuesserLost game storedMsg))
                                            -- Third, check if this was the final turn
                                            else if isFinalTurn game then do
                                                let updatedGameMap = foldr (\p -> M.delete (playerUserId p)) gameMap (gamePlayers game)
                                                echo "Draw!"
                                                return (game, (updatedGameMap, TurnLimitExceeded game storedMsg))
                                            -- Else, no player has won so update the game
                                            else return (updatedGame, (gameMap, GameContinues updatedGame storedMsg))
                                        Nothing -> return (game, (gameMap, InvalidGame))
                                Nothing -> return (game, (gameMap, InvalidGuess))
                        else return (game, (gameMap, InvalidGameState $ gameState game))
                Nothing -> return (gameMap, InvalidGame)

onMessageReactionAdd :: ReactionInfo -> Games -> DiscordHandler ()
onMessageReactionAdd reaction games = do
    let msgId = reactionMessageId reaction
    let channelId = reactionChannelId reaction
    let userId = reactionUserId reaction
    let emoji = reactionEmoji reaction

    echo $ emojiName emoji
    if emojiName emoji == "✅" then do
        -- To maintain thread-safety and keep IO out of locked sections, initialisation must be done in stages
        -- 1. Validate that the game should be started
        --    -> Change state to StartingGame if the request is valid
        -- 2. If game is starting then send IO requests
        -- 3. Modify game with results of IO operations and change state to InGame
        maybeGameVar <- liftIO $ getGameVar games userId

        for_ maybeGameVar $ \gameVar -> do
            -- The first (and only the first) valid reaction will return the game
            maybeGame <- liftIO $ modifyMVar gameVar $ \game -> do
                let player2 = getPlayerByIndex game 1
                if (msgId == storedMessageId (gameChallengeMsg game) && (gameIsWaitingForOpponent game) && (playerUserId player2 == userId)) then do
                    let updatedGame = game { gameState = StartingGame }
                    return (updatedGame, Just updatedGame)
                else
                    return (game, Nothing)

            -- Initialise the game and then start it
            for_ maybeGame $ \game -> do
                let player2 = getPlayerByIndex game 1
                let challengerId = gameChallengerId game

                -- Create the thread where players will send guesses
                threadId <- createGuessThread channelId challengerId userId

                -- Send the message containing the player's names
                let player1 = getPlayerByIndex game 0
                let player1Name = playerName player1
                let player2Name = playerName player2
                maybePlayerNamesMsg <- sendPlayerNamesMsg channelId player1Name player2Name

                -- Create the 6 rows required by the worduel game, these will be edited as the rounds progress
                msgs <- catMaybes <$> replicateM 6 (sendInitialRowMsg channelId)

                -- Generate the hidden words and send them to the players
                wordIndex1 <- randomRIO (0, length targetWords - 1)
                wordIndex2 <- randomRIO (0, length targetWords - 1)
                let word1 = targetWords !! wordIndex1
                let word2 = targetWords !! wordIndex2
                sendDM challengerId word1
                sendDM userId word2

                let updatedPlayer1 = Player { playerUserId = challengerId, playerName = player1Name, playerHiddenWord = word1 }
                let updatedPlayer2 = Player { playerUserId = userId, playerName = player2Name, playerHiddenWord = word2 }
                let updatedGame = game
                        { gameGuessChannelId = Just threadId
                        , gameChallengerId = challengerId
                        , gamePlayers = [updatedPlayer1, updatedPlayer2]
                        , gamePlayerNamesMsg = maybePlayerNamesMsg
                        , gameState = InGame
                            { gameStateCurrentPlayer = 0
                            , gameStateCurrentTurn = 0
                            , gameStateGuesses = msgs }
                        }

                maybeResult <- liftIO $ modifyMVar gameVar $ \game -> return (updatedGame, Just (updatedGame, challengerId, threadId))

                for_ maybeResult $ \(game, challengerId, threadId) -> do
                    void . restCall $ R.CreateMessage threadId ("<@" <> showT challengerId <> ">'s turn")

                    -- Add the target squares to the 2nd player's column
                    -- TODO - This is a race condition with updateRowWithGuess
                    --for_ (getCurrentTurnMsg game) $ \storedMsg -> do
                    --    updateRowWithTarget game storedMsg
    else if emojiName emoji == "❌" then do
        maybeGameVar <- liftIO $ getGameVar games userId

        for_ maybeGameVar $ \gameVar -> do
            maybeGame <- liftIO $ modifyMVar gameVar $ \game -> do
                if gameIsWaitingForOpponent game then do
                    let updatedGame = game { gameState = StoppingGame }
                    return (game, Just updatedGame)
                else return (game, Nothing)

            for_ maybeGame $ \game -> do
                void . restCall $ R.DeleteMessage (channelId, storedMessageId $ gameChallengeMsg game)
                liftIO $ modifyMVar_ games $ \gameMap -> do
                    return $ foldr (\p -> M.delete (playerUserId p)) gameMap (gamePlayers game)
    else return ()

    where
        getGameVar :: Games -> UserId -> IO (Maybe (MVar Game))
        getGameVar games userId = do
            gameMap <- readMVar games
            return $ M.lookup userId gameMap
