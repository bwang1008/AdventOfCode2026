import Data.List

main = do
    fileContentString <- readFile "day04/input.txt"
    print(myActualMain fileContentString)

myActualMain :: String -> Int
myActualMain fileContentString =
    let lines = interpretFileContents fileContentString in
    let minInstructionLengths = map findMinValidConfiguration lines in
    sum minInstructionLengths

findMinValidConfiguration :: String -> Int
findMinValidConfiguration s =
    let n = (length s) in
    let inputs = [1..n] in
    let myFunc = isValidConfiguration s in
    let configuationStatuses = map myFunc inputs in
    let zipped = zip inputs configuationStatuses in
    let validConfigurations = filter snd zipped in
    let (validLengths, _) = unzip validConfigurations in
    minimum validLengths

isValidConfiguration :: String -> Int -> Bool
isValidConfiguration s instructionLength =
    let charLocations = nub $ countCharLocations s instructionLength 0 [] in
    let distinctPositions = nub $ map snd charLocations in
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
