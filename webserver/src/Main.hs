{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE ViewPatterns #-}

module Main (main) where

import Control.Monad
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C
import Data.Char
import Data.List
import Data.Maybe
import Data.String
import Data.Word
import Network.Simple.TCP

data HttpRequest = HttpRequest
    { method :: HttpMethod
    , path :: String
    , requestHeaders :: [HttpHeader]
    , requestBody :: BS.ByteString
    }
    deriving (Show)

type HttpHeader = (String, String)

data HttpResponse = HttpResponse
    { responseCode :: Int
    , responseHeaders :: [HttpHeader]
    , responseBody :: BS.ByteString
    }

data HttpMethod
    = Get
    | Post
    | Update
    | Put
    | Patch
    | Delete
    | Query
    | Search
    | Options
    | Head
    deriving (Show, Eq, Enum)

main :: IO ()
main = serve HostAny "8000" (serveConnection)

serveConnection :: (Socket, SockAddr) -> IO ()
serveConnection (socket, _) = do
    request <- parseRequest socket
    print request
    sendResponse socket $
        HttpResponse
            { responseCode = 200
            , responseHeaders = []
            , responseBody = BS.empty
            }
    -- request <- parseRequest socket
    closeSock socket

recvByte :: Socket -> IO (Maybe Word8)
recvByte socket = do
    maybeBytes <- fmap BS.unpack <$> (recv socket 1)
    pure $ maybeBytes >>= listToMaybe

recvLine :: Socket -> IO (Maybe String)
recvLine socket = fmap (C.unpack . BS.pack) <$> recvLine' [] socket

recvLine' :: [Word8] -> Socket -> IO (Maybe [Word8])
recvLine' line socket = case unsnoc line of
    -- 10 == \n    13 == \r
    Just (_, 10) -> pure . Just $ filter (/= 13) $ take (length line - 1) line
    _ -> do
        maybeByte <- recvByte socket
        case maybeByte of
            Just b -> recvLine' (line ++ [b]) socket
            Nothing -> pure Nothing

sendHeaders :: Socket -> [HttpHeader] -> IO ()
sendHeaders socket headers = do
    let headerLines = (\(a, b) -> a ++ ": " ++ b ++ "\r\n") <$> headers
    (fmap $ const ())
        . sequence
        $ (send socket) . fromString
            <$> headerLines

sendResponse :: Socket -> HttpResponse -> IO ()
sendResponse socket response = do
    let headers = ("content-length", "0") : responseHeaders response
    send socket $ fromString . unwords $ ["HTTP/1.0", show . responseCode $ response, "unknown"]
    sendHeaders socket headers

-- sendBody socket $ responseBody response

parseMethod :: String -> Maybe HttpMethod
parseMethod method' = find (\x -> fmap toUpper (show x) == fmap toUpper method') $ enumFrom Get

parseMethodLine :: String -> Maybe (HttpMethod, String)
parseMethodLine s = case words s of
    [method', path', _] -> (,path') <$> parseMethod method'
    _ -> Nothing

parseHeader :: String -> Maybe HttpHeader
parseHeader (span (/= ':') -> (_, [])) = Nothing
parseHeader (span (/= ':') -> (a, b)) = Just (a, b)

recvUntilEmptyLn :: Socket -> IO [String]
recvUntilEmptyLn socket = do
    line <- recvLine socket
    case line of
        Just "" -> pure []
        Nothing -> pure []
        Just line' -> (line' :) <$> recvUntilEmptyLn socket

parseRequest :: Socket -> IO (Either String HttpRequest)
parseRequest socket = do
    methodLine <- recvLine socket
    headerLines <- recvUntilEmptyLn socket
    let method' = join $ parseMethodLine <$> methodLine
    pure $ do
        (method'', path') <- case method' of
            Nothing -> Left "failed to parse method"
            Just x -> Right x
        let headers' = parseHeader <$> headerLines >>= \case Just x -> [x]; Nothing -> []
        pure $
            HttpRequest
                { method = method''
                , path = path'
                , requestHeaders = headers'
                , requestBody = BS.empty
                }
