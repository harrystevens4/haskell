{-# LANGUAGE LambdaCase #-}

module Ini where

import Data.Char
import Data.List
import qualified Data.Map as Map

infixl 9 .>
(.>) :: (a -> b) -> (b -> c) -> (a -> c)
(.>) = flip (.)

newtype Ini = Ini [IniSection] deriving (Show)

type IniSection = (String, Map.Map String String)

trimWhitespace :: String -> String
trimWhitespace = takeWhile (not . isSpace) . dropWhile (isSpace)

parseIni :: String -> Maybe Ini
parseIni =
    lines
        .> map (takeWhile (/= '#'))
        .> map trimWhitespace
        .> filter (/= "")
        .> foldl (\acc x -> acc >>= parseLine x) (Just [])
        .> fmap Ini

maybeLast :: [a] -> Maybe a
maybeLast [x] = Just x
maybeLast (_ : xs) = maybeLast xs
maybeLast [] = Nothing

listMidSection :: [a] -> Maybe (a, [a], a)
listMidSection xs = do
    (h, t) <- uncons xs
    (mid, l) <- unsnoc t
    pure (h, mid, l)

parseSectionHeader :: String -> Maybe String
parseSectionHeader x = do
    s <- listMidSection x
    case s of
        ('[', xs, ']') -> Just xs
        _ -> Nothing

splitOnce :: (a -> Bool) -> [a] -> Maybe ([a], [a])
splitOnce _ [] = Nothing
splitOnce p (x : xs)
    | p x = Just ([], xs)
    | otherwise = (\(a, b) -> (x : a, b)) <$> splitOnce p xs

-- >>> splitOnce (=='=') "key=value"
-- Just ("key","value")

-- >>> splitOnce (=='=') "key=value=other"
-- Just ("key","value=other")

-- >>> splitOnce (=='=') "keyvalueother"
-- Nothing

parseLine :: String -> [IniSection] -> Maybe [IniSection]
parseLine line [] = parseLine line $ [("global", Map.empty)]
parseLine line (s : ss) = case parseSectionHeader line of
    Just header -> Just $ (header, Map.empty) : s : ss
    Nothing -> do
        (key, value) <- splitOnce (== '=') line
        Just $ (Map.insert key value `mapSnd` s) : ss

mapSnd :: (t -> b) -> (a, t) -> (a, b)
mapSnd f (a, b) = (a, f b)

-- >>> parseIni exampleIni
-- Just (Ini [("^/files(|/.*)$",[("dirListing","True")]),("global",[("hideDotFiles","True")])])

exampleIni :: [Char]
exampleIni =
    ""
        ++ "hideDotFiles=True\n"
        ++ "[^/files(|/.*)$]\n"
        ++ "dirListing=True\n"
