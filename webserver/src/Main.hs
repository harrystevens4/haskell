{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE ViewPatterns #-}

module Main (main) where

import Data.ByteString as BS
import Foreign
import Foreign.C.Error
import Foreign.C.String
import Foreign.C.Types
import Http
import Network.Simple.TCP
import System.Posix.Files

foreign import ccall "unistd.h chroot" libcChroot :: CString -> IO CInt
foreign import ccall "string.h strerror" libcStrerror :: CInt -> IO CString

main :: IO ()
main = do
    chroot "."
    serveHttp HostAny "8000" serveRequest

chroot :: FilePath -> IO ()
chroot path = do
    status <- withCAString path libcChroot
    Errno errno <- getErrno
    errorMsg <- libcStrerror errno >>= peekCString
    if status /= 0 then error $ "chroot failed: " ++ errorMsg else pure ()

serveRequest :: HttpRequest -> IO HttpResponse
serveRequest HttpRequest{path} = do
    pathExists <- fileExist path
    if pathExists
        then do
            isFile <- isRegularFile <$> getFileStatus path
            if isFile
                then do
                    contents <- BS.readFile path
                    pure
                        HttpResponse
                            { responseCode = 200
                            , responseHeaders = []
                            , responseBody = contents
                            }
                else
                    pure
                        HttpResponse
                            { responseCode = 308
                            , responseHeaders = [("Location", path ++ "index.html")]
                            , responseBody = "Path is a directory"
                            }
        else
            pure
                HttpResponse
                    { responseCode = 404
                    , responseHeaders = []
                    , responseBody = BS.empty
                    }
