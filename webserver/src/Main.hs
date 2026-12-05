{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultilineStrings #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE ViewPatterns #-}

module Main (main) where

import Data.ByteString as BS hiding (foldr, sort)
import Data.ByteString.Char8 as C (pack)
import Data.List
import Files
import Http
import HttpConstants
import Libc
import Network.Simple.TCP
import System.Posix.Directory
import Text.Regex.TDFA

main :: IO ()
main = do
    strftime "[%H:%M:%S] starting" >>= putStrLn
    chroot "."
    serveHttp HostAny "80" serveRequest

serveRequest :: HttpRequest -> IO HttpResponse
serveRequest r@(GetRequest p)
    | reMatch ".*" p = directoryListing r
serveRequest r@(GetRequest _) = serveFiles r
serveRequest _ =
    pure
        HttpResponse
            { responseCode = statusMethodNotAllowed
            , responseHeaders = []
            , responseBody = BS.empty
            }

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
    print indexExists
    print pathType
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
