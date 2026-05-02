
listLength::[Int] -> Int
listLength xs =lisHelper xs Nothing

lisHelper::[Int] -> Maybe Int -> Int
lisHelper [] _ = 0
lisHelper (x:xs) prev = 
    let skip = lisHelper xs prev
        takeIt = 
            case prev of
                Nothing -> 1 + lisHelper xs (Just x)
                Just p -> if x > p 
                    then 1+ lisHelper xs (Just x)
                else 0
    in max skip takeIt

data Coins = Coins {
    quarters :: Int
    ,dimes :: Int
    ,nickels :: Int
    ,pennies :: Int
} deriving (Show, Eq)

toIdeal :: Int -> Coins
toIdeal total =
    let (q, remQ) = total `divMod` 25
        (d, remD) = remQ `divMod` 10
        (n, p) = remD `divMod` 5
    in Coins q d n p

makeIdeal :: Coins -> Coins
makeIdeal c = toIdeal totalCents
    where totalCents = (quarters c * 25) + (dimes c * 10) + (nickels c * 5) + pennies c

combineIdeal :: Coins -> Coins -> Coins
combineIdeal c1 c2 = toIdeal (val c1 + val c2)
  where val c = (quarters c * 25) + (dimes c * 10) + (nickels c * 5) + pennies c

groupConsecutive::Eq a => [a] -> [[a]]
groupConsecutive [] = []
groupConsecutive xs = 
    reverse $ foldl step [[head xs]] (zip xs (tail xs))
        where step (curr:rest) (a,b)
                | a==b = (b: curr) : rest
                | otherwise = [b] : curr : rest

factorialFun:: Int-> Int
factorialFun 0 = 1
factorialFun n
    | n > 0 = n * factorialFun (n-1)
    | otherwise = -1

power:: Int -> Int -> Int
power n e = go n e 1
    where
        go _ 0 acc = acc
        go n e acc = go n (e-1) (acc * n)

every_other::[a] -> [a]
every_other [] = []
every_other [a] = [a]
every_other (h1:h2:t) = h1:(every_other t)

domino_cycle:: [(Int, Int)] -> Bool
domino_cycle tiles = dcHelp $ tiles ++ [(head tiles)]

dcHelp::[(Int,Int)] -> Bool
dcHelp [a] = True
dcHelp (d1:d2:t)
    | (snd d1) /= (fst d2)= False

mergedSortedList::[Int] -> [Int] -> [Int]
mergedSortedList list1 list2 = mergeHelper list1 list2 []

mergeHelper::[Int] -> [Int] -> [Int] -> [Int]
mergeHelper [] [] acc = acc
mergeHelper [] list2 acc = acc ++ list2
mergeHelper list1  [] acc = acc ++ list1
mergeHelper (h1:t1) (h2:t2) acc
    | h1 == h2 = mergeHelper t1 t2 (acc ++ [h1,h2])
    | h1 < h2 = mergeHelper t1 (h2:t2) (acc ++ [h1])
    | h2 < h1 = mergeHelper (h1:t1) t2 (acc ++ [h2])

oddTest:: Int -> Bool
oddTest n = odd n

-- remainingList, currVal, currRun,currMax
maxConsec::[Int] -> Int -> Int -> Int -> Int
maxConsec [] prev currRun currMax 
    | currRun > currMax = currRun
    | currRun <= currMax = currMax
maxConsec (h:t) prev currRun currMax
    | h == prev = maxConsec t prev (currRun+1) currMax 
    | currRun > currMax = maxConsec t h 1 currRun 
    | otherwise = maxConsec t h 1 currMax

maxWrap :: [Int] -> Int
maxWrap[] = 0
maxWrap (h:t) = maxConsec t h 1 0

leftMax::[Int] -> (Int, Int)
leftMax [] = (0, 0)
leftMax (h:t) = check t h 1 
    where 
        check [] currentMax count = (count, currentMax)
        check (y:ys) currentMax count
            | y>= currentMax = check ys y (count+1)
            | otherwise = check ys currentMax count

directMax::[Int] ->Int
directMax [] = 0
directMax xs = 
    let (leftCount,_) = leftMax xs
        (rightCount,_) = leftMax(reverse xs)
    in leftCount + rightCount

palindromeChecker::[Int] -> Bool
palindromeChecker [] = True
palindromeChecker [x] = True
palindromeChecker (h:t)
    | h == last t = palindromeChecker (init t) -- Init gets everything but last memeber.
    | otherwise = False

isPrime::Int -> Bool
isPrime n = length [x | x <- [1..n], n`mod` x ==0] == 2

factors::Int -> [Int]
factors n = [x | x<- [1..n], n `mod` x == 0]

solveQuadratic:: Double -> Double -> Double -> (Double, Double)
solveQuadratic a b c = 
    let discrimnant = b * b -4 * a *c
        rootDisc = sqrt discrimnant
    in ((-b + rootDisc)/(2*a), (-b - rootDisc)/(2 *a))

collatz::Int -> [Int]
collatz 0 = []
collatz 1 = [1]
collatz x
    | x`mod`2==0 = [x]++ collatz (x`div`2) 
    | otherwise = [x]++ collatz (x*3+1)

countPrimeFactor::Int -> Int
countPrimeFactor n =  length primeFactors
    where
        posFact = [2 .. n-1]
        factors = filter (\x -> n `mod` x == 0) posFact
        primeFactors = filter isPrime factors
   
strRot::Int -> String -> String
strRot n str= 
    let boundedN = n `mod` (length str)
    in drop boundedN str ++ take boundedN str

strReverse:: String -> String -> String
strReverse [] acc
    |acc == [] = []
    |otherwise = acc
strReverse (head : tail) acc = strReverse tail (head:acc)

oddReplacer::[Int] -> [Int]
oddReplacer [] = []
oddReplacer myList = [if odd x then 0 else x | x <- myList]

isSubList:: Eq a => [a] -> [a] -> Bool
isSubList [] _ = True
isSubList _ [] = False
isSubList (x:xs) (y:ys) = x==y && isSubList xs ys

isListSub:: Eq a => [a] -> [a] -> Bool
isListSub [] _ = True
isListSub _ [] = False
isListSub sub (y:ys)
    | isSubList sub (y:ys) = True
    | otherwise = isSubList sub ys

oddInNum::Int -> Int
oddInNum n = 
    let 
        s = show n
        transform '1' = '0'
        transform '3' = '0'
        transform '5' = '0'
        transform '7' = '0'
        transform '9' = '0'
        transform c = c
        newStr = map transform s
    in read newStr

replaceInOdd::[Int] -> [Int]
replaceInOdd mylist = map oddInNum mylist

dropN::[Int] -> Int -> [Int]
dropN [] _ = []
dropN (x:xs) 0 = xs
dropN (x:xs) n = x : dropN xs (n-1)

main:: IO()
main = do
    putStrLn "hi"