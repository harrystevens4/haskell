module Files where

import System.Posix.Files

data FileType
    = RegularFile
    | Directory
    | Other
    | NonExistent
    deriving (Show, Eq)

classifyPath :: FilePath -> IO FileType
classifyPath p = do
    pathExists <- fileExist p
    if pathExists
        then do
            isFile <- isRegularFile <$> getFileStatus p
            isDir <- isDirectory <$> getFileStatus p
            case (isFile, isDir) of
                (True, _) -> pure RegularFile
                (_, True) -> pure Directory
                _ -> pure Other
        else pure NonExistent

-- >>> classifyPath "index.html"
-- RegularFile
