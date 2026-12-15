import Data.List
import Data.Containers.ListUtils

-- took 14min 49sec :)

main = do
    fileContentString <- readFile "day04/input.txt"
    print(myActualMain fileContentString)

myActualMain :: String -> Int
myActualMain fileContentString =
    let lines = interpretFileContents fileContentString in
    -- played around in ghci, am not 100% what below means.
    -- why not foldl?
    let bigLine = foldr (++) "" lines in
    findFirstValidConfiguration bigLine

findFirstValidConfiguration :: String -> Int
findFirstValidConfiguration s =
    let increment n = n + 1 in
    let myFilterFunction = isValidConfiguration s in
    until myFilterFunction increment 1

isValidConfiguration :: String -> Int -> Bool
isValidConfiguration s instructionLength =
    let charLocations = nubOrd $ countCharLocations s instructionLength 0 [] in
    let distinctPositions = nubOrd $ map snd charLocations in
    (length charLocations) == (length distinctPositions)

countCharLocations :: String -> Int -> Int -> [(Char, Int)] -> [(Char, Int)]
countCharLocations "" instructionLength index accumulator = accumulator
countCharLocations (c:s2) instructionLength index accumulator =
    case c of
        '?' -> countCharLocations s2 instructionLength (index + 1) accumulator
        c ->
            countCharLocations s2 instructionLength (index + 1) (accumulator ++ [(c, mod index instructionLength)])

-- read file

interpretFileContents :: String -> [String]
interpretFileContents fileContentString =
    let wordsWithNewLine = splitStr fileContentString '\n' in
    reverse $ drop 1 $ reverse wordsWithNewLine

splitStrHelper :: String -> Char -> [String] -> String -> [String]
splitStrHelper "" delimiter accumulator currentWord = currentWord:accumulator
splitStrHelper (s: ss) delimiter accumulator currentWord =
    if s == delimiter
    then
        splitStrHelper ss delimiter (currentWord:accumulator) ""

    else
        splitStrHelper ss delimiter accumulator (currentWord ++ [s])

splitStr :: String -> Char -> [String]
splitStr s delimiter =
    reverse $ splitStrHelper s delimiter [] ""
