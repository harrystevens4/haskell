{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE ViewPatterns #-}

module Main (main) where

import Data.ByteString as BS
import Data.String
import Http
import Network.Simple.TCP

main :: IO ()
main = serveHttp HostAny "8000" serveRequest

serveRequest :: HttpRequest -> IO HttpResponse
serveRequest _ = do
    pure
        HttpResponse
            { responseCode = 200
            , responseHeaders = []
            , responseBody = fromString "hello from webserver"
            }
