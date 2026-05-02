module Segment (segment) where

{--
    Fill in the segment function below. Use as many helpers as you want.
    Test your code by running 'cabal test' from the simple_tester_hs directory.
--}
dirs = [('U', (0, 1)), ('D', (0, -1)), ('L', (-1, 0)),('R', (1, 0))]

distance:: (Int, Int) -> (Int, Int)-> Int
distance (x1, y1)(x2,y2) = abs (x1-x2)+abs (y1-y2)

segment :: (Int, Int) -> (Int, Int) -> [Int] -> [Char]
segment start finish lines =
    let totalLength = sum lines in
        if distance start finish > totalLength
            then ""
            else case search start finish lines "" totalLength of
                Just path -> path
                Nothing -> ""

mapMaybe :: (a -> Maybe b) -> [a] -> [b]
mapMaybe _ [] = []
mapMaybe f(x:xs)=
    case f x of
        Just y -> y : mapMaybe f xs
        Nothing -> mapMaybe f xs

listToMaybe :: [a] -> Maybe a
listToMaybe []    = Nothing
listToMaybe (x:_) = Just x

search :: (Int, Int)-> (Int, Int)-> [Int]-> [Char]-> Int -> Maybe [Char]
search current finish [] path _=
    if current == finish then Just path else Nothing
search(x, y) finish(len:rest) path remaining =
    let remainingAfter = remaining - len
        tryDir (dirChar, (dx, dy))=
           let newPos = (x + dx * len, y + dy * len)
               dist = distance newPos finish
            in if dist > remainingAfter || odd (remainingAfter - dist)
                then Nothing
                else search newPos finish rest (path ++ [dirChar]) remainingAfter
    in listToMaybe $ mapMaybe tryDir dirs