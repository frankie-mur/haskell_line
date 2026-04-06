module Lib
    ( 
        PadMode(..),
        numberAndIncrementNonEmptyLines,
        numberNonEmptyLines,
        numberAllLines,
        prettyNumberedLines
    ) where
import Data.Char (isSeparator, isPrint)
import Data.List.NonEmpty (nonEmpty)


type NumberedLines = [(Maybe Int, String)]

data PadMode = PadLeft | PadRight | PadCenter

prettyNumberedLines :: PadMode -> NumberedLines -> [String]
prettyNumberedLines mode lineNums =
    let (nums, text) = unzip lineNums 
        numberStrings = map (maybe "" show) nums
        maxLength = maximum (map length numberStrings)
        -- <$> is same as map
        paddedNumbers = pad mode maxLength <$> numberStrings
    in zipWith (\n l -> n ++ " " ++ l) paddedNumbers text

pad :: PadMode -> Int -> String -> String
pad mode n str = 
    let diff = n - length str 
        padding = replicate diff ' '
    in case mode of 
        PadLeft -> padding ++ str
        PadRight -> str ++ padding 
        PadCenter -> 
            let diffHalf = diff `div` 2 
                paddingHalf = replicate diffHalf ' '
                in paddingHalf ++ str ++ paddingHalf

numberLines :: (String -> Bool) -> (String -> Bool) -> [String] -> NumberedLines
numberLines shouldInr shouldNumber text = 
    let go :: Int -> [String] -> NumberedLines
        go _ [] = []
        go counter (x : xs) = case (shouldInr x, shouldNumber x) of
            (True, True) -> (Just counter, x) : go (counter + 1) xs
            (True, False) -> (Nothing, x) : go (counter + 1) xs
            (False, True) -> (Just counter, x) : go counter xs
            (False, False) -> (Nothing, x) : go counter xs
    in go 1 text

isEmpty :: String -> Bool
isEmpty str = 
    null str
        || all (\s -> not (isPrint s) || isSeparator s) str

isNotEmpty :: String -> Bool
isNotEmpty str = not $ isEmpty str

numberAllLines :: [String] -> NumberedLines
numberAllLines = numberLines (const True) (const True) 

numberNonEmptyLines :: [String] -> NumberedLines
numberNonEmptyLines = numberLines (const True) isNotEmpty

numberAndIncrementNonEmptyLines :: [String] -> NumberedLines
numberAndIncrementNonEmptyLines = numberLines isNotEmpty isNotEmpty