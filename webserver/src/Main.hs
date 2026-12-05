{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultilineStrings #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE ViewPatterns #-}

module Main (main) where

import Data.ByteString as BS hiding (foldr)
import Data.ByteString.Char8 as C (pack)
import Http
import HttpConstants
import Libc
import Network.Simple.TCP
import System.Posix.Directory
import System.Posix.Files
import Text.Regex.TDFA

main :: IO ()
main = do
    strftime "[%H:%M:%S] starting" >>= putStrLn
    chroot "."
    serveHttp HostAny "80" serveRequest

serveRequest :: HttpRequest -> IO HttpResponse
serveRequest r@(GetRequest p)
    | reMatch "^/src/.*" p = directoryListing r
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
    files <- listDir' d
    closeDirStream d
    pure files

listDir' :: DirStream -> IO [String]
listDir' d = do
    x <- readDirStreamMaybe d
    case x of
        Just path -> (path :) <$> listDir' d
        Nothing -> pure []

directoryListing :: HttpRequest -> IO HttpResponse
directoryListing r@HttpRequest{path = p} = do
    pathExists <- fileExist p
    if pathExists
        then do
            isFile <- isRegularFile <$> getFileStatus p
            if isFile
                then serveFiles r
                else do
                    files <- listDir p
                    let listings = files >>= \x -> "<li><a href=\"" ++ x ++ "\">" ++ x ++ "</a></li>"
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
        else
            pure
                HttpResponse
                    { responseCode = statusNotFound
                    , responseHeaders = []
                    , responseBody = BS.empty
                    }

serveFiles :: HttpRequest -> IO HttpResponse
serveFiles r = do
    let path' = path r
    pathExists <- fileExist path'
    if pathExists
        then do
            isFile <- isRegularFile <$> getFileStatus path'
            if isFile
                then do
                    contents <- BS.readFile path'
                    pure
                        HttpResponse
                            { responseCode = statusOK
                            , responseHeaders = []
                            , responseBody = contents
                            }
                else
                    pure
                        HttpResponse
                            { responseCode = statusPermanentRedirect
                            , responseHeaders = [("Location", path' ++ "index.html")]
                            , responseBody = "Path is a directory"
                            }
        else
            pure
                HttpResponse
                    { responseCode = statusNotFound
                    , responseHeaders = []
                    , responseBody = BS.empty
                    }

reMatch :: String -> String -> Bool
reMatch r s = s =~ r
