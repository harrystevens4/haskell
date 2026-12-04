{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE ViewPatterns #-}

module Main (main) where

import Data.ByteString as BS
import Http
import HttpConstants
import Libc
import Network.Simple.TCP
import System.Posix.Files

main :: IO ()
main = do
    strftime "[%H:%M:%S] starting" >>= putStrLn
    chroot "."
    serveHttp HostAny "80" serveRequest

serveRequest :: HttpRequest -> IO HttpResponse
serveRequest (GetRequest r) = do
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
serveRequest _ =
    pure
        HttpResponse
            { responseCode = statusMethodNotAllowed
            , responseHeaders = []
            , responseBody = BS.empty
            }
