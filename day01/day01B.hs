import Data.List

main = do
    fileContentString <- readFile "day01/input.txt"
    print(myActualMain fileContentString)


myActualMain :: String -> Int
myActualMain fileContentString =
    let wordsWithNewLine = splitStr fileContentString ',' in
    let words = reverse $ drop 1 $ reverse wordsWithNewLine in
    let nums = convertStringListToIntList words in
    let bottom3 = bottom3Items nums in
    multiplyFirst3Items bottom3


countItemHelper :: [Int] -> Int -> Int
countItemHelper [] desired = 0
countItemHelper (x : xs) desired = countItemHelper xs desired + (if x == desired then 1 else 0)

bottom3Items :: [Int] -> [Int]
bottom3Items myList =
    let mySortedList = nub myList in
    let application = countItemHelper myList in
    let myCounts = map application mySortedList in
    let zipped = zip mySortedList myCounts in
    let mySorted = sortOn snd zipped in
    let (myA, myB) = unzip mySorted in
    take 3 myA

multiplyFirst3ItemsHelper :: [Int] -> Int -> Int
multiplyFirst3ItemsHelper [] index = 1
multiplyFirst3ItemsHelper (x : xs) index =
    if index == 3
    then
        1
    else
        (multiplyFirst3ItemsHelper xs (1 + index)) * x

multiplyFirst3Items :: [Int] -> Int
multiplyFirst3Items myList = multiplyFirst3ItemsHelper myList 0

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
