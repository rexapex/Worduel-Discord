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
                        maybeGameVar <- addGameToMap games [sid, opponentId]
                        case maybeGameVar of
                            Just gameVar -> createChallengeMsg intr sid opponentId guildId gameVar
                            Nothing      -> echo "Failed to initialise game, no game var"
                _ -> echo "Failed to create game, missing sender ID and/or required msg options"

                --modifyMVar games $ \gameMap -> do
                --    case M.lookup sid gameMap of
                --        Just _ -> do
                --            void . restCall $
                --                R.CreateInteractionResponse
                --                    (interactionId intr)
                --                    (interactionToken intr)
                --                    (interactionResponseBasic "You're already in a game!")
                --            echo "Failed to create game, user is already in a game!"
                --        Nothing             -> do
                --            -- Create a challenge msg then add the returned game to the global map
                --            case guildId of
                --                Just _ -> do
                --                    maybeGame <- createChallengeMsg intr sid guildId maybeOptions
                --                    case maybeGame of
                --                        Just game -> do
                --                            gameVar <- newMVar game :: TVar Game
                --                            forM_ (gamePlayers game) $ \p -> modifyMVar games (M.insert (playerUserId p) gameVar)
                --                        Nothing   -> echo "Failed to add game to map, no game object"
                --                                  >> gameMap
                --                Nothing -> do
                --                    void . restCall $
                --                        R.CreateInteractionResponse
                --                            (interactionId intr)
                --                            (interactionToken intr)
                --                            (interactionResponseBasic "Failed to create a new game, only available in a server")
                --                    echo "Failed to create a new game, no guild ID provided"
                --                    gameMap
            --Nothing -> do
            --    void . restCall $
            --        R.CreateInteractionResponse
            --            (interactionId intr)
            --            (interactionToken intr)
            --            (interactionResponseBasic "Failed to create a new game, couldn't get ID of user")
            --    echo "Failed to create a new game, couldn't get ID of user"
    }
    where
        addGameToMap :: Games -> [UserId] -> DiscordHandler (Maybe (MVar Game))
        addGameToMap games userIds@(senderId:_) = do
            liftIO . modifyMVar games $ \gameMap -> do
                case M.lookup senderId gameMap of
                    Just _  -> return (gameMap, Nothing)
                    Nothing -> do
                        let game = Game {}
                        gameVar <- newMVar game
                        return (foldr (\uid -> M.insert uid gameVar) gameMap userIds, Just gameVar)

createChallengeMsg :: Interaction -> UserId -> UserId -> Maybe GuildId -> MVar Game -> DiscordHandler ()
createChallengeMsg intr senderId opponentId guildId gameVar = do
    --case maybeOptions of
    --    Just (OptionsDataValues values) -> do
    --        let maybePlayerOption = find(\case OptionDataValueUser { optionDataValueName = name } -> name == "player"
    --                                           _                                                  -> False) values
    --        for_ maybePlayerOption $ \playerOption -> do
    --            let opponentId = optionDataValueUser playerOption
                maybeBot <- restCall R.GetCurrentUser
                for_ maybeBot $ \bot -> do
                    if senderId /= opponentId && opponentId /= userId bot then do
                        result <- restCall $ R.CreateInteractionResponse
                                (interactionId intr)
                                (interactionToken intr)
                                (interactionResponseBasic $ "<@" <> showT opponentId <> ">, <@" <> showT senderId <> "> challenged you to a game of Worduel");
                        case result of
                            Right _ -> do
                                -- Fetch the original interaction response message
                                msgResult <- restCall $ R.GetOriginalInteractionResponse (interactionApplicationId intr) (interactionToken intr)
                                case msgResult of
                                    Right msg -> do
                                        -- Send a reaction to the message
                                        let msgId = messageId msg
                                        let channelId = messageChannelId msg
                                        sendReaction channelId msgId ":white_check_mark:"
                                        sendReaction channelId msgId ":x:"

                                        senderName   <- requestPlayerName senderId guildId
                                        opponentName <- requestPlayerName opponentId guildId

                                        let player1 = Player { playerUserId = senderId, playerName = senderName, playerHiddenWord = "" }
                                        let player2 = Player { playerUserId = opponentId, playerName = opponentName, playerHiddenWord = "" }
                                        let newGame = createGame player1 player2 (StoredMessage channelId msgId)

                                        --GlobalState games <- liftIO $ readIORef globalState
                                        --liftIO $ writeIORef globalState (GlobalState (newGame : games))
                                        liftIO $ modifyMVar_ gameVar (\_ -> return newGame)
                                    Left err -> echo $ "Failed to fetch original message: " <> showT err
                            Left err -> echo $ "Failed to send challenge msg response: " <> showT err
                    else void . restCall $ R.CreateInteractionResponse
                            (interactionId intr)
                            (interactionToken intr)
                            (interactionResponseBasic "Invalid opponent");
     --   _ -> return Nothing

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
updateRowWithTarget game msg = do
    case gameCurrentPlayer game of
        0 -> editMsg msg ":black_large_square: :black_large_square: :black_large_square: :black_large_square: :black_large_square:          <a:target_square_1:1512552920586129650> <a:target_square_1:1512552920586129650> <a:target_square_1:1512552920586129650> <a:target_square_1:1512552920586129650> <a:target_square_1:1512552920586129650>"
        1 -> editMsg msg "<a:target_square_1:1512552920586129650> <a:target_square_1:1512552920586129650> <a:target_square_1:1512552920586129650> <a:target_square_1:1512552920586129650> <a:target_square_1:1512552920586129650>          :black_large_square: :black_large_square: :black_large_square: :black_large_square: :black_large_square:"
    echo ""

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

--getGameOfUser :: UserId -> [Game] -> Maybe Game
--getGameOfUser uid games = do 
--    let x :: Game -> Bool
--        x g = uid `elem` [ playerUserId p | p <- gamePlayers g ]
--    let y :: Maybe Game
--        y = find x games
--    y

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
                      | InvalidGame

onMessageCreate :: Message -> Games -> DiscordHandler ()
onMessageCreate msg games = do
    let txt = T.toLower $ messageContent msg
    let uid = userId $ messageAuthor msg
    --gameMap <- readTVar games
    --gameVar <- M.lookup uid gameMap
    --for_ gameVar $ \game -> do
    --modifyMVar games $ \gameMap -> do
    --    let maybeGameVar = M.lookup uid gameMap
    --    case maybeGameVar of
    --        Just gameVar -> do
    --            modifyMVar gameVar $ \game -> do
    --                --echo $ "Current Turn: " <> showT game
    --                let maybeUpdatedGame = processPlayerAction game (messageChannelId msg) uid txt
    --                case maybeUpdatedGame of
    --                    Just updatedGame -> do
    --                        --echo $ "Current Turn after Update: " <> showT updatedGame
    --                        --for (getCurrentTurnMsg game) $ \storedMsg -> do
    --                        case getCurrentTurnMsg game of
    --                            Just storedMsg -> do
    --                                --updateRowWithGuess game storedMsg txt
    --                                -- First, check if the guess matches the opponent's hidden word
    --                                if txt == (playerHiddenWord $ getOpponent game) then do
    --                                    --let updatedGames = deleteGame game games
    --                                    --liftIO $ writeIORef globalState (GlobalState updatedGames)
    --                                    --let discordAction = do
    --                                    --        updateRowWithGuess game storedMsg txt
    --                                    --        sendReaction (messageChannelId msg) (messageId msg) ":partying_face:"
    --                                    --        sendWinnerMsg (messageChannelId msg) (messageAuthor msg) " has won the duel!"
    --                                    --        mapM_ (\p -> sendWordRevealMsg (messageChannelId msg) p) (gamePlayers game)
    --                                    let updatedGameMap = foldr (\p -> M.insert (playerUserId p) gameVar) gameMap (gamePlayers game)
    --                                    echo "Guesser Wins!"
    --                                    --forM_ (gamePlayers game) $ do \p -> modifyTVar' games (M.delete (playerUserId p))
    --                                    (game, (updatedGameMap, Just discordAction))
    --                                -- Second, check if the guess matches the current player's hidden word
    --                                else if Just txt == (playerHiddenWord <$> getPlayerById game uid) then do
    --                                    --let updatedGames = deleteGame game games
    --                                    --liftIO $ writeIORef globalState (GlobalState updatedGames)
    --                                    --forM_ (gamePlayers game) $ do \p -> modifyTVar' games (M.delete (playerUserId p))
    --                                    --let discordAction = do
    --                                    --        updateRowWithGuess game storedMsg txt
    --                                    --        sendReaction (messageChannelId msg) (messageId msg) ":sob:"
    --                                    --        sendWinnerMsg (messageChannelId msg) (messageAuthor msg) " guessed their own word!"
    --                                    --        mapM_ (\p -> sendWordRevealMsg (messageChannelId msg) p) (gamePlayers game)
    --                                    let updatedGameMap = foldr (\p -> M.delete (playerUserId p)) gameMap (gamePlayers game)
    --                                    echo "Opponent Wins!"
    --                                    (game, (updatedGameMap, Just discordAction))
    --                                -- Third, check if this was the final turn
    --                                else if gameCurrentTurn game == 5 then do
    --                                    --let updatedGames = deleteGame game games
    --                                    --liftIO $ writeIORef globalState (GlobalState updatedGames)
    --                                    --forM_ (gamePlayers game) $ do \p -> modifyTVar' games (M.delete (playerUserId p))
    --                                    --let discordAction = do
    --                                    --        updateRowWithGuess game storedMsg txt
    --                                    --        sendReaction (messageChannelId msg) (messageId msg) ":thumbsdown:"
    --                                    --        sendWinnerMsg (messageChannelId msg) (messageAuthor msg) " failed to guess correctly, game ends in a draw!"
    --                                    --        mapM_ (\p -> sendWordRevealMsg (messageChannelId msg) p) (gamePlayers game)
    --                                    let updatedGameMap = foldr (\p -> M.delete (playerUserId p)) gameMap (gamePlayers game)
    --                                    echo "Draw!"
    --                                    (game, (updatedGameMap, Just discordAction))
    --                                -- Else, no player has won so update the game
    --                                else do
    --                                    --let updatedGames = updatedGame : deleteGame game games
    --                                    --liftIO $ writeIORef globalState (GlobalState updatedGames)
    --                                    --writeTVar gameVar updatedGame
    --                                    --let discordAction = do
    --                                    --        updateRowWithGuess game storedMsg txt
    --                                    --        sendReaction (messageChannelId msg) (messageId msg) ":white_check_mark:"
    --                                    --        let p = getPlayerByIndex updatedGame (gameCurrentPlayer updatedGame)
    --                                    --        void . restCall $ R.CreateMessage (messageChannelId msg) ("<@" <> showT (playerUserId p) <> ">'s turn")
    --                                    --        -- Add the target squares to the last player's column
    --                                    --        for_ (getCurrentTurnMsg updatedGame) $ \storedMsg -> do
    --                                    --            updateRowWithTarget updatedGame storedMsg
    --                                    (updatedGame, (gameMap, Just discordAction))
    --                            Nothing -> (game, (gameMap, Nothing))
    --                    Nothing -> sendReaction (messageChannelId msg) (messageId msg) ":x:"
    --                            >> (game, (gameMap, Nothing))
    --        Nothing -> return (gameMap, Nothing)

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
            let p = getPlayerByIndex game (gameCurrentPlayer game)
            void . restCall $ R.CreateMessage (messageChannelId msg) ("<@" <> showT (playerUserId p) <> ">'s turn")
            -- Add the target squares to the last player's column
            for_ (getCurrentTurnMsg game) $ \storedMsg -> do
                updateRowWithTarget game storedMsg
        InvalidGuess -> do
            sendReaction (messageChannelId msg) (messageId msg) ":x:"
        InvalidGame -> do
            echo "Failed to update game, game is invalid"

        -- Run the discord action
        --discordAction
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
                        let maybeUpdatedGame = processPlayerAction game (messageChannelId msg) uid txt
                        case maybeUpdatedGame of
                            Just updatedGame -> do
                                --echo $ "Current Turn after Update: " <> showT updatedGame
                                --for (getCurrentTurnMsg game) $ \storedMsg -> do
                                case getCurrentTurnMsg game of
                                    Just storedMsg -> do
                                        --updateRowWithGuess game storedMsg txt
                                        -- First, check if the guess matches the opponent's hidden word
                                        if txt == (playerHiddenWord $ getOpponent game) then do
                                            --let updatedGames = deleteGame game games
                                            --liftIO $ writeIORef globalState (GlobalState updatedGames)
                                            --let discordAction = do
                                            --        updateRowWithGuess game storedMsg txt
                                            --        sendReaction (messageChannelId msg) (messageId msg) ":partying_face:"
                                            --        sendWinnerMsg (messageChannelId msg) (messageAuthor msg) " has won the duel!"
                                            --        mapM_ (\p -> sendWordRevealMsg (messageChannelId msg) p) (gamePlayers game)
                                            let updatedGameMap = foldr (\p -> M.insert (playerUserId p) gameVar) gameMap (gamePlayers game)
                                            echo "Guesser Wins!"
                                            --forM_ (gamePlayers game) $ do \p -> modifyTVar' games (M.delete (playerUserId p))
                                            return (game, (updatedGameMap, GuesserWon game storedMsg))
                                        -- Second, check if the guess matches the current player's hidden word
                                        else if Just txt == (playerHiddenWord <$> getPlayerById game uid) then do
                                            --let updatedGames = deleteGame game games
                                            --liftIO $ writeIORef globalState (GlobalState updatedGames)
                                            --forM_ (gamePlayers game) $ do \p -> modifyTVar' games (M.delete (playerUserId p))
                                            --let discordAction = do
                                            --        updateRowWithGuess game storedMsg txt
                                            --        sendReaction (messageChannelId msg) (messageId msg) ":sob:"
                                            --        sendWinnerMsg (messageChannelId msg) (messageAuthor msg) " guessed their own word!"
                                            --        mapM_ (\p -> sendWordRevealMsg (messageChannelId msg) p) (gamePlayers game)
                                            let updatedGameMap = foldr (\p -> M.delete (playerUserId p)) gameMap (gamePlayers game)
                                            echo "Opponent Wins!"
                                            return (game, (updatedGameMap, GuesserLost game storedMsg))
                                        -- Third, check if this was the final turn
                                        else if gameCurrentTurn game == 5 then do
                                            --let updatedGames = deleteGame game games
                                            --liftIO $ writeIORef globalState (GlobalState updatedGames)
                                            --forM_ (gamePlayers game) $ do \p -> modifyTVar' games (M.delete (playerUserId p))
                                            --let discordAction = do
                                            --        updateRowWithGuess game storedMsg txt
                                            --        sendReaction (messageChannelId msg) (messageId msg) ":thumbsdown:"
                                            --        sendWinnerMsg (messageChannelId msg) (messageAuthor msg) " failed to guess correctly, game ends in a draw!"
                                            --        mapM_ (\p -> sendWordRevealMsg (messageChannelId msg) p) (gamePlayers game)
                                            let updatedGameMap = foldr (\p -> M.delete (playerUserId p)) gameMap (gamePlayers game)
                                            echo "Draw!"
                                            return (game, (updatedGameMap, TurnLimitExceeded game storedMsg))
                                        -- Else, no player has won so update the game
                                        else do
                                            --let updatedGames = updatedGame : deleteGame game games
                                            --liftIO $ writeIORef globalState (GlobalState updatedGames)
                                            --writeTVar gameVar updatedGame
                                            --let discordAction = do
                                            --        updateRowWithGuess game storedMsg txt
                                            --        sendReaction (messageChannelId msg) (messageId msg) ":white_check_mark:"
                                            --        let p = getPlayerByIndex updatedGame (gameCurrentPlayer updatedGame)
                                            --        void . restCall $ R.CreateMessage (messageChannelId msg) ("<@" <> showT (playerUserId p) <> ">'s turn")
                                            --        -- Add the target squares to the last player's column
                                            --        for_ (getCurrentTurnMsg updatedGame) $ \storedMsg -> do
                                            --            updateRowWithTarget updatedGame storedMsg
                                            return (updatedGame, (gameMap, GameContinues updatedGame storedMsg))
                                    Nothing -> return (game, (gameMap, InvalidGame))
                            Nothing -> return (game, (gameMap, InvalidGuess))
                Nothing -> return (gameMap, InvalidGame)

onMessageReactionAdd :: ReactionInfo -> Games -> DiscordHandler ()
onMessageReactionAdd reaction games = do
    let msgId = reactionMessageId reaction
    let channelId = reactionChannelId reaction
    let userId = reactionUserId reaction
    let emoji = reactionEmoji reaction

    echo $ emojiName emoji
    if emojiName emoji == "✅" then do
        -- Get the game, get the stored msg, get the channel id
        --gameMap <- readTVar games
        --gameVar <- M.lookup userId gameMap

        -- only solution is to modifyMVar twice
        -- 1. modify game with started flag
        --    -> return true if game was started by this request
        -- 2. if started then do IO operations
        -- 3. modify game with results of IO operations
        -- 4. can't let other update actions access until this is finished
        maybeGameVar <- liftIO $ getGameVar games userId

        for_ maybeGameVar $ \gameVar -> do
            -- The first (and only the first) valid reaction will return the game
            maybeGame <- liftIO $ modifyMVar gameVar $ \game -> do
                let player2 = getPlayerByIndex game 1
                if (msgId == storedMessageId (gameChallengeMsg game) && (gameCurrentTurn game == -1) && (playerUserId player2 == userId)) then do
                    let updatedGame = game { gameCurrentTurn = 0 }
                    return (updatedGame, Just updatedGame)
                else
                    return (game, Nothing)

            -- Initialise the game and then start it
            for_ maybeGame $ \game -> do
                let player2 = getPlayerByIndex game 1
                --if (msgid == storedmessageid (gamechallengemsg game) && (gamecurrentturn game == -1) && (playeruserid player2 == userid)) then do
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
                        , gameCurrentPlayer = 0
                        , gameCurrentTurn = 0
                        , gameGuesses = msgs }

                maybeResult <- liftIO $ modifyMVar gameVar $ \game -> do
                    return (updatedGame, Just (updatedGame, challengerId, threadId))
                    --else
                    --    return (game, nothing)

                for_ maybeResult $ \(game, challengerId, threadId) -> do
                    void . restCall $ R.CreateMessage threadId ("<@" <> showT challengerId <> ">'s turn")

                    -- Add the target squares to the 2nd player's column
                    for_ (getCurrentTurnMsg game) $ \storedMsg -> do
                        updateRowWithTarget game storedMsg
    else if emojiName emoji == "❌" then do
        --gameMap <- readTVar games
        maybeGameVar <- liftIO $ getGameVar games userId

        for_ maybeGameVar $ \gameVar -> do
            maybeGame <- liftIO $ modifyMVar gameVar $ \game -> do
                -- TODO - Check state of game
                return (game, Just game)

            for_ maybeGame $ \game -> do
                void . restCall $ R.DeleteMessage (channelId, storedMessageId $ gameChallengeMsg game)
                liftIO $ modifyMVar_ games $ \gameMap -> do
                    --for_ (M.lookup userId gameMap) $ \gameVar -> do
                    --    game <- readMVar gameVar
                    --    void . restCall $ R.DeleteMessage (channelId, storedMessageId $ gameChallengeMsg game)
                    return $ foldr (\p -> M.delete (playerUserId p)) gameMap (gamePlayers game)
                    --when (userId `elem` ([playerUserId p | p <- gamePlayers game])) $ do
                        --forM_ (gamePlayers game) $ do \p -> modifyTVar' games (M.delete (playerUserId p))
                        --let updatedGames = deleteGame game games
                        --liftIO $ writeIORef globalState (GlobalState updatedGames)
    else return ()

    where
        getGameVar :: Games -> UserId -> IO (Maybe (MVar Game))
        getGameVar games userId = do
            gameMap <- readMVar games
            return $ M.lookup userId gameMap

--deleteGame :: Game -> [Game] -> [Game]
--deleteGame = deleteBy (\x y -> gameId x == gameId y)

--getGameVar :: Games -> UserId -> Maybe Game
--getGameVar games uid = atomically $ do
--    gameMap <- readTVar games
--    case M.lookup sid gameMap of
--        Just gameVar -> atomically $ do
--            game <- readTVar gameVar
--            Just game
--        Nothing -> Nothing
