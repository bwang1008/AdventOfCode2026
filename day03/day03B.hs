import Data.List

main = do
    fileContentString <- readFile "day03/input.txt"
    print(myActualMain fileContentString)

-- myActualMain :: String -> Int
myActualMain fileContentString =
    let lines = interpretFileContents fileContentString in
    let trees = treeLocations lines in
    countHowManySquares trees

countHowManySquares :: [(Int, Int)] -> Int
countHowManySquares trees = div (countHowManySquaresHelper trees trees trees) 4

countHowManySquaresHelper :: [(Int, Int)] -> [(Int, Int)] -> [(Int, Int)] -> Int
countHowManySquaresHelper trees [] _ = 0
countHowManySquaresHelper trees (x:xs) [] =
    countHowManySquaresHelper trees xs trees

countHowManySquaresHelper trees (x:xs) (y:ys) =
    (countSquaresFromSide x y trees) + (countHowManySquaresHelper trees (x:xs) ys)

countSquaresFromSide :: (Int, Int) -> (Int, Int) -> [(Int, Int)] -> Int
countSquaresFromSide (row1, col1) (row2, col2) trees =
    case ((row1 == row2) && (col1 == col2)) of
        True -> 0
        False ->
            let dx = row2 - row1 in
            let dy = col2 - col1 in
            let point3 = (row1 + dy, col1 - dx) in
            let point4 = (row1 + dy + dx, col1 - dx + dy) in
            if (existsInTree point3 trees) && (existsInTree point4 trees) then 1 else 0

existsInTree :: (Int, Int) -> [(Int, Int)] -> Bool
existsInTree (row, col) trees =
    let filterFunction (r2, c2) = (r2 == row) && (c2 == col) in
    let filtered = filter filterFunction trees in
    case length filtered of
        1 -> True
        _ -> False


-- parse file

treeLocations :: [String] -> [(Int, Int)]
treeLocations fileLines =
    treeLocationAllRows fileLines 0

treeLocationAllRows :: [String] -> Int -> [(Int, Int)]
treeLocationAllRows [] row = []
treeLocationAllRows (line: rest) row =
    (treeLocationsRow line row) ++ (treeLocationAllRows rest (row + 1))

treeLocationsRow :: String ->  Int ->  [(Int, Int)]
treeLocationsRow s row =
    treeLocationsRowHelper s row 0 []

treeLocationsRowHelper :: String ->  Int ->  Int -> [(Int, Int)] -> [(Int, Int)]
treeLocationsRowHelper "" row col accumulator = accumulator
treeLocationsRowHelper (s: s2) row col accumulator =
    case s == '#' of
        False -> treeLocationsRowHelper s2 row (col + 1) accumulator
        True -> treeLocationsRowHelper s2 row (col + 1) (accumulator ++ [(row, col)])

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
