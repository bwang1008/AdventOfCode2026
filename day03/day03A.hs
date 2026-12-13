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
countHowManySquares trees = countHowManySquaresHelper trees trees

countHowManySquaresHelper :: [(Int, Int)] -> [(Int, Int)] -> Int
countHowManySquaresHelper trees [] = 0
countHowManySquaresHelper trees (tree: remainingTrees) =
    (countHowManySquaresFrom tree trees) + (countHowManySquaresHelper trees remainingTrees)

countHowManySquaresFrom :: (Int, Int) -> [(Int, Int)] -> Int
countHowManySquaresFrom (row, col) trees =
    let distRows :: [Int]
        distRows = distSameRow row col trees in
    let distCols :: [Int]
        distCols = distSameCol row col trees in
    let sameDist = intersect distRows distCols in
    let myMapFunction d = (row + d, col + d) in
    let candidateOppositeCorners = map myMapFunction sameDist in
    let oppositeCorners = intersect candidateOppositeCorners trees in
    length oppositeCorners

distSameRow :: Int -> Int -> [(Int, Int)] -> [Int]
distSameRow row col trees =
    let filterFunction (r2, c2) = (r2 == row) && (c2 > col) in
    let filtered = filter filterFunction trees in
    let distFunction (_, c) = c - col in
    map distFunction filtered

distSameCol :: Int -> Int -> [(Int, Int)] -> [Int]
distSameCol row col trees =
    let filterFunction (r2, c2) = (r2 > row) && (c2 == col) in
    let filtered = filter filterFunction trees in
    let distFunction (r, _) = r - row in
    map distFunction filtered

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
