{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE ViewPatterns #-}

module Main (main) where

import qualified Data.ByteString as BS
import Data.ByteString.Char8 as C (pack)
import Data.List
import qualified Data.Map as Map
import Data.Maybe
import Files
import Http
import HttpConstants
import Ini
import Libc
import Network.Simple.TCP
import System.Posix.Directory
import Text.Read
import Text.Regex.TDFA

main :: IO ()
main = do
    configContents <- readFile "webserver.ini"
    config <- case parseIni configContents of
        Just c -> pure c
        Nothing -> error "couldnt parse config"
    print config
    strftime "[%H:%M:%S] starting" >>= putStrLn
    chroot "."
    serveHttp HostAny "80" (serveRequest config)

serveRequest :: Ini -> HttpRequest -> IO HttpResponse
serveRequest c@(Ini sections) r@(GetRequest p) = do
    pathType <- classifyPath p
    putStrLn $
        "==> "
            ++ show p
            ++ " matched rule: "
            ++ show
                ( do
                    (n, _) <- sections
                    if reMatch n p || n == "global"
                        then [n]
                        else []
                )
    case pathType of
        RegularFile | canServeFiles c p -> serveFiles r
        Directory | pathHasDirListing c p -> directoryListing r
        Directory | canServeFiles c (p ++ "index.html") -> serveFiles r
        _ ->
            pure
                HttpResponse
                    { responseCode = statusNotFound
                    , responseHeaders = []
                    , responseBody = "<h1>404 Not found</h1>"
                    }
serveRequest _ _ =
    pure
        HttpResponse
            { responseCode = statusMethodNotAllowed
            , responseHeaders = []
            , responseBody = "<h1>Only GET requests are allowed</h1>"
            }

-- >>> canServeFiles (Ini [("^/files($|/.*$)",Map.fromList [("dirListing","True")]),("/webserver.ini",Map.fromList [("serveFiles","False")]),("^/.*\\..*$",Map.fromList [("serveFiles","False")]),("global",Map.fromList [])]) "/index.html"
-- False

canServeFiles :: Ini -> FilePath -> Bool
canServeFiles (Ini sections) p = fromMaybe True $ do
    matchingSectionKs <-
        listToMaybe $ do
            (n, ks) <- sections
            if reMatch n p || n == "global"
                then [ks]
                else []
    canServe <- Map.lookup "serveFiles" matchingSectionKs
    readMaybe canServe

pathHasDirListing :: Ini -> FilePath -> Bool
pathHasDirListing (Ini sections) p = fromMaybe False $ do
    matchingSectionKs <-
        listToMaybe $ do
            (n, ks) <- sections
            if reMatch n p || n == "global"
                then [ks]
                else []
    canServe <- Map.lookup "dirListing" matchingSectionKs
    readMaybe canServe

-- >>> reMatch "^/src/.*" "/src/"
-- True

-- replace :: String -> String -> String -> String
-- replace (Data.Text.pack -> a) (Data.Text.pack -> b) (Data.Text.pack -> c) =
--     Data.Text.unpack $ Data.Text.replace a b c
--
-- stringFmt :: [(String, String)] -> String -> String
-- stringFmt fmt str =
--     foldr
--         ( \(var, val) acc ->
--             replace ("{" ++ var ++ "}") val acc
--         )
--         str
--         fmt

listDir :: FilePath -> IO [String]
listDir p = do
    d <- openDirStream p
    files <- listDir' p d
    closeDirStream d
    pure files

listDir' :: FilePath -> DirStream -> IO [String]
listDir' basePath d = do
    x <- readDirStreamMaybe d
    case x of
        Just path -> do
            fileType <- classifyPath $ basePath ++ path
            let suffix = if fileType == Directory then "/" else ""
            ((path ++ suffix) :) <$> listDir' basePath d
        Nothing -> pure []

directoryListing :: HttpRequest -> IO HttpResponse
directoryListing r@HttpRequest{path = p} = do
    pathType <- classifyPath p
    case pathType of
        RegularFile -> serveFiles r
        Directory -> do
            files <- listDir p
            let listings = sort files >>= \x -> "<li><a href=\"" ++ x ++ "\">" ++ x ++ "</a></li>"
            pure
                . httpResponseOK
                . C.pack
                $ ""
                    ++ "<head>"
                    ++ "<title>directory listing</title>"
                    ++ "</head>"
                    ++ "<body>"
                    ++ "<h1>"
                    ++ "Directory listing for "
                    ++ p
                    ++ "</h1>"
                    ++ "<ul>"
                    ++ listings
                    ++ "</ul>"
                    ++ "</body>"
        NonExistent ->
            pure
                HttpResponse
                    { responseCode = statusNotFound
                    , responseHeaders = []
                    , responseBody = BS.empty
                    }
        Other ->
            pure
                HttpResponse
                    { responseCode = statusUnsupportedMediaType
                    , responseHeaders = []
                    , responseBody = BS.empty
                    }

serveFiles :: HttpRequest -> IO HttpResponse
serveFiles HttpRequest{path = p} = do
    pathType <- classifyPath p
    indexExists <- (== RegularFile) <$> classifyPath (p ++ "index.html")
    case pathType of
        RegularFile -> do
            contents <- BS.readFile p
            pure
                HttpResponse
                    { responseCode = statusOK
                    , responseHeaders = []
                    , responseBody = contents
                    }
        Directory
            | indexExists ->
                pure
                    HttpResponse
                        { responseCode = statusPermanentRedirect
                        , responseHeaders = [("Location", p ++ "index.html")]
                        , responseBody = "Path is a directory"
                        }
        _ ->
            pure
                HttpResponse
                    { responseCode = statusNotFound
                    , responseHeaders = []
                    , responseBody = BS.empty
                    }

reMatch :: String -> String -> Bool
reMatch r s = s =~ r

-- >>> reMatch "^/files($|/.*$)" "/files/ksdfjkjdfas"
-- True
