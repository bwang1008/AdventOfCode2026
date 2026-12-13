import Data.List

main = do
    fileContentString <- readFile "day02/input.txt"
    print(myActualMain fileContentString)

myActualMain :: String -> Int
myActualMain fileContentString =
    let lines = interpretFileContents fileContentString in
    case lines of
         [] -> error "invalid input file"
         (x: xs) ->  interpretLine x 'r'

interpretLine :: String -> Char -> Int
interpretLine command startingChar =
    robotTravelDistance (processString command startingChar) startingChar

robotTravelDistance :: String -> Char -> Int
robotTravelDistance "" startingChar = 0
robotTravelDistance (x: xs) startingChar =
    (getLetterDistance startingChar x) + (robotTravelDistance xs x)

processString :: String -> Char -> String
processString s startingChar =
    processStringHelper s startingChar ""

processStringHelper :: String -> Char -> String -> String
processStringHelper s startingChar accumulator =
    case s of
        "" -> accumulator
        s ->
            let (nextFurtherChar, smallerString) = selectAndRemoveNextChar startingChar s in
            processStringHelper smallerString nextFurtherChar (accumulator ++ [nextFurtherChar])

selectAndRemoveNextChar :: Char -> String -> (Char, String)
selectAndRemoveNextChar startingChar "" = (startingChar, "")
selectAndRemoveNextChar startingChar s =
    let nextFurtherChar = selectNextFurthestChar startingChar s in
    let smallerString = removeCharFromString s nextFurtherChar in
    (nextFurtherChar, smallerString)

selectNextFurthestChar :: Char -> String -> Char
selectNextFurthestChar c1 s =
    case s of
        "" -> error "no characters left to select"
        s ->
            let myMap = getLetterDistance c1 in
            let dists = fmap myMap s in
            let charsAndDists = zip s dists in
            let sortedCharsAndDists = reverse $ sortOn snd charsAndDists in
            let (myA, myB) = unzip sortedCharsAndDists in
            case myA of
                [] -> error "Should not be possible"
                (x: xs) -> x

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

-- string utilities

removeCharFromString :: String -> Char -> String
removeCharFromString s c = removeCharFromStringHelper s c "" False

removeCharFromStringHelper :: String -> Char -> String -> Bool -> String
removeCharFromStringHelper s c accumulator found =
    case found of
        True -> accumulator ++ s
        False ->
            case s of
                "" -> error "Did not find character c in s"
                (c2: s2) ->
                    case c2 == c of
                        True -> removeCharFromStringHelper s2 c accumulator True
                        False -> removeCharFromStringHelper s2 c (accumulator ++ [c2]) False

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
