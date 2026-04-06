module Main (main) where

import System.Environment
import Lib (numberAllLines, prettyNumberedLines, PadMode(..), numberNonEmptyLines)
import Data.Maybe (mapMaybe)

data LineNumberOption 
    = ReverseNumbering 
    | SkipEmptyLine
    | LeftAlign 
    deriving (Eq)

readLines :: FilePath -> IO [String]
readLines file = do
    content <- readFile file
    return $ lines content 


main :: IO ()
main = do
    args <- getArgs
    let (mfilePath, options) = parseArguments args
        numberFunc = 
            if SkipEmptyLine `elem` options 
                then numberNonEmptyLines
                else numberAllLines
        
        padMode =
            if LeftAlign `elem` options
                then PadRight
                else PadLeft
        
        go filePath = do
            fileLines <- readLines filePath
            let numbered = numberFunc fileLines 
                prettyNumbered = prettyNumberedLines padMode numbered
                revNumbered = numberFunc $ reverse fileLines
                revPretty = reverse $ prettyNumberedLines padMode revNumbered
            mapM_ 
                putStrLn 
                (if ReverseNumbering `elem` options
                    then revPretty
                    else prettyNumbered
                    )
        
    maybe
        (printHelpMsg "Missing filename")
        go
        mfilePath



printHelpMsg :: String -> IO ()
printHelpMsg msg = do
    putStrLn $ msg 
    progName <- getProgName
    putStrLn $ "Usage: " ++ progName ++ " <filename>"
    putStrLn $ "Options:"
    putStrLn " --reverse    - Reverse the numebring"
    putStrLn " --skip-empty - Skip numbering empty lines"
    putStrLn " --left-align - Use left-aligned numbers"

parseArguments :: [String] -> (Maybe FilePath, [LineNumberOption])
parseArguments args = case reverse args of 
    [] -> (Nothing, [])
    (filePath : lineArgs) -> (Just filePath, mapMaybe lineOptionFromString lineArgs)


lineOptionFromString :: String -> Maybe LineNumberOption
lineOptionFromString "--revesrse" = Just ReverseNumbering
lineOptionFromString "--skip-empty" = Just SkipEmptyLine
lineOptionFromString "--left-align" = Just LeftAlign
lineOptionFromString _ = Nothing