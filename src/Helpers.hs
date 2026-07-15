{-# LANGUAGE OverloadedStrings #-}

module Helpers where

import qualified Data.Text as T
import qualified Data.Text.IO as TIO

import Control.Monad.IO.Class
import Control.Monad.Catch (try, SomeException)
import Text.Read (readMaybe)

import Discord.Types

echo :: MonadIO m => T.Text -> m ()
echo = liftIO . TIO.putStrLn

showT :: Show a => a -> T.Text
showT = T.pack . show

fromBot :: Message -> Bool
fromBot = userIsBot . messageAuthor

getToken :: IO T.Text
getToken = TIO.readFile "./auth-token.secret"

getGuildId :: IO (Maybe GuildId)
getGuildId = do
    maybeGuildIdString <- try $ readFile "./guildid.secret" :: IO (Either SomeException String)
    case maybeGuildIdString of
        Left _ -> echo "Failed to open `guildid.secret`, guild commands will not be registered: " >> pure Nothing
        Right guildIdString -> do
            case readMaybe guildIdString of
                Just g  -> pure $ Just g
                Nothing -> echo "Could not read guild id from `guildid.secret`, guild commands will not be registered" >> pure Nothing
