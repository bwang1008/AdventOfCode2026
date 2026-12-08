import Data.List
import System.IO

main = do
    fileContentString <- readFile "day01/input.txt"
    print(myActualMain fileContentString)


myActualMain :: String -> Int
myActualMain fileContentString =
    let wordsWithNewLine = splitStr fileContentString ',' in
    let words = reverse $ tail $ reverse wordsWithNewLine in
    let nums = convertStringListToIntList words in
    let top3 = top3Items nums in
    (head top3) * (head $ tail top3) * (head $ tail $ tail top3)


countItemHelper :: [Int] -> Int -> Int
countItemHelper [] desired = 0
countItemHelper (x : xs) desired = countItemHelper xs desired + (if x == desired then 1 else 0)

top3Items :: [Int] -> [Int]
top3Items myList =
    let mySortedList = nub myList in
    let application = countItemHelper myList in
    let myCounts = map application mySortedList in
    let zipped = zip mySortedList myCounts in
    let mySorted = reverse $ sortOn snd zipped in
    let (myA, myB) = unzip mySorted in
    take 3 myA


splitStrHelper :: String -> Char -> [String] -> String -> [String]
splitStrHelper "" delimiter accumulator currentWord = currentWord:accumulator
splitStrHelper (s: ss) delimiter accumulator currentWord =
    if s == '\n'
    then
        splitStrHelper ss delimiter (currentWord:accumulator) ""

    else
        splitStrHelper ss delimiter accumulator (currentWord ++ [s])

splitStr :: String -> Char -> [String]
splitStr s delimiter =
    reverse $ splitStrHelper s delimiter [] ""

convertStringListToIntList :: [String] -> [Int]
convertStringListToIntList myList =
    let mymap x = read x :: Int in
    map mymap myList
