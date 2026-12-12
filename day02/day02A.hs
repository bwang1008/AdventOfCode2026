import Data.List

main = do
    fileContentString <- readFile "day02/input.txt"
    print(myActualMain fileContentString)

myActualMain :: String -> Int
myActualMain fileContentString =
    let lines = interpretFileContents fileContentString in
    case lines of
         [] -> error "invalid input file"
         (x: xs) ->  interpretLine 'r' x

getLetterIndex :: Char -> Int
getLetterIndex letter =
    case letter of
        'r' -> 0
        'o' -> 1
        'y' -> 2
        'g' -> 3
        'b' -> 4
        'v' -> 5

getLetterDistance :: Char -> Char -> Int
getLetterDistance c1 c2 =
    case c1 == c2 of
        True -> 6
        False ->
            let d1 :: Int
                d1 = getLetterIndex c1 in
            let d2 :: Int
                d2 = getLetterIndex c2 in
            let dist :: Int
                dist = mod ((6 + d2) - d1) 6 in
            (if dist == 0 then 6 else dist)

interpretLine :: Char -> String -> Int
interpretLine c1 "" = 0
interpretLine c1 (x: xs) =
    (getLetterDistance c1 x) + (interpretLine x xs)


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
