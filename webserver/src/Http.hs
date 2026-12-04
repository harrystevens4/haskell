{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE ViewPatterns #-}

module Http where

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
    deriving (Show)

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

-- >>> :t serve
-- serve
--   :: MonadIO m =>
--      HostPreference
--      -> ServiceName -> ((Socket, SockAddr) -> IO ()) -> m a

serveHttp :: HostPreference -> ServiceName -> (HttpRequest -> IO HttpResponse) -> IO ()
serveHttp host service f = serve host service (serveConnection f)

serveConnection ::
    (HttpRequest -> IO HttpResponse) ->
    (Socket, SockAddr) ->
    IO ()
serveConnection f (socket, _) = do
    request <- recvRequest socket
    case request of
        Left e -> putStrLn e
        Right request' -> do
            putStrLn $
                "> "
                    ++ (show . method) request'
                    ++ " "
                    ++ path request'
            response <- f request'
            putStrLn $
                "< "
                    ++ (show . responseCode) response
                    ++ " "
                    ++ lookupStatus (responseCode response)
            sendResponse socket response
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
    Just (_, 10) ->
        pure . Just $
            filter (/= 13) $
                take (length line - 1) line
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
    let body = responseBody response
    let headers = ("Content-Length", show . BS.length $ body) : responseHeaders response
    let code = responseCode response
    send socket
        $ (<> "\r\n")
            . fromString
            . unwords
        $ ["HTTP/1.0", show code, lookupStatus code]
    sendHeaders socket headers
    send socket "\r\n"
    send socket body

hexDigits :: String
hexDigits = "0123456789abcdef"

(.>) :: (a -> b) -> (b -> c) -> (a -> c)
(.>) = flip (.)

parseHex :: String -> Int
parseHex =
    takeWhile (`elem` hexDigits)
        .> fmap (\d -> findIndex (== d) hexDigits)
        .> (>>= \case Just i -> [i]; _ -> [])
        .> reverse
        .> zip [16 ^ x | x <- [0 :: Int ..]]
        .> foldr (\(placeVal, digit) acc -> acc + placeVal * digit) 0

-- >>> parseHex "2b3"
-- 691

-- sendBody socket $ responseBody response
recvChunked :: Socket -> IO BS.ByteString
recvChunked socket = do
    maybeChunkSize <- fmap parseHex <$> recvLine socket
    case maybeChunkSize of
        Just i | i > 0 -> do
            p <- BS.append . (fromMaybe BS.empty) <$> recv socket i <*> recvChunked socket
            _ <- recvLine socket
            pure p
        _ -> pure BS.empty

parseMethod :: String -> Maybe HttpMethod
parseMethod method' = find (\x -> fmap toUpper (show x) == fmap toUpper method') $ enumFrom Get

parseMethodLine :: String -> Maybe (HttpMethod, String)
parseMethodLine s = case words s of
    [method', path', _] -> (,path') <$> parseMethod method'
    _ -> Nothing

recvHeader :: String -> Maybe HttpHeader
recvHeader (span (/= ':') -> (_, [])) = Nothing
recvHeader (span (/= ':') -> (a, b)) = Just (a, dropWhile (\x -> x == ' ' || x == ':') b)

recvUntilEmptyLn :: Socket -> IO [String]
recvUntilEmptyLn socket = do
    line <- recvLine socket
    case line of
        Just "" -> pure []
        Nothing -> pure []
        Just line' -> (line' :) <$> recvUntilEmptyLn socket

recvRequest :: Socket -> IO (Either String HttpRequest)
recvRequest socket = do
    methodLine <- recvLine socket
    headerLines <- recvUntilEmptyLn socket
    let headers' = recvHeader <$> headerLines >>= \case Just x -> [x]; Nothing -> []
    let method' = join $ parseMethodLine <$> methodLine
    case method' of
        Nothing -> pure . Left $ "failed to parse method"
        Just (method'', path') -> do
            content <-
                if any (\(k, v) -> (toLower <$> k) == "transfer-encoding" && (toLower <$> v) == "chunked") headers'
                    then recvChunked socket
                    else pure BS.empty
            pure . Right $
                HttpRequest
                    { method = method''
                    , path = path'
                    , requestHeaders = headers'
                    , requestBody = content
                    }

lookupStatus :: Int -> String
lookupStatus status = case find ((== status) . fst) statusCodeMap of
    Just (_, m) -> m
    Nothing -> "Unknown"

statusCodeMap :: [(Int, String)]
statusCodeMap =
    [ (100, "Continue")
    , (101, "Switching Protocols")
    , (102, "Processing")
    , (103, "Early Hints")
    , (200, "OK")
    , (201, "Created")
    , (202, "Accepted")
    , (203, "Non-Authoritative Information")
    , (204, "No Content")
    , (205, "Reset Content")
    , (206, "Partial Content")
    , (207, "Multi-Status")
    , (208, "Already Reported")
    , (226, "IM Used")
    , (300, "Multiple Choices")
    , (301, "Moved Permanently")
    , (302, "Found")
    , (303, "See Other")
    , (304, "Not Modified")
    , (305, "Use Proxy")
    , (307, "Temporary Redirect")
    , (308, "Permanent Redirect")
    , (400, "Bad Request")
    , (401, "Unauthorized")
    , (402, "Payment Required")
    , (403, "Forbidden")
    , (404, "Not Found")
    , (405, "Method Not Allowed")
    , (406, "Not Acceptable")
    , (407, "Proxy Authentication Required")
    , (408, "Request Timeout")
    , (409, "Conflict")
    , (410, "Gone")
    , (411, "Length Required")
    , (412, "Precondition Failed")
    , (413, "Payload Too Large")
    , (414, "URI Too Long")
    , (415, "Unsupported Media Type")
    , (416, "Range Not Satisfiable")
    , (417, "Expectation Failed")
    , (418, "I'm a teapot")
    , (421, "Misdirected Request")
    , (422, "Unprocessable Entity")
    , (423, "Locked")
    , (424, "Failed Dependency")
    , (425, "Too Early")
    , (426, "Upgrade Required")
    , (428, "Precondition Required")
    , (429, "Too Many Requests")
    , (431, "Request Header Fields Too Large")
    , (451, "Unavailable For Legal Reasons")
    , (500, "Internal Server Error")
    , (501, "Not Implemented")
    , (502, "Bad Gateway")
    , (503, "Service Unavailable")
    , (504, "Gateway Timeout")
    , (505, "HTTP Version Not Supported")
    , (506, "Variant Also Negotiates")
    , (507, "Insufficient Storage")
    , (508, "Loop Detected")
    , (510, "Not Extended")
    , (511, "Network Authentication Required")
    ]
