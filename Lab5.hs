module Lab5 (third_last, every_other, is_cyclops, domino_cycle, tukeys_ninther) where

{--
    Add your functions for lab 5 below. Function and type signatures are 
    provided below, along with dummy return values.
    Add your code below each signature, but to not modify the types.
       
    Test your code by running 'cabal test' from the lab5 directory.
--}
    

third_last :: [a] -> a
third_last [x,_,_] = x
third_last (_:xs)  = third_last xs


every_other :: [a] -> [a]
every_other []  = []
every_other [x]  = [x]
every_other (x:_:rest) = x : every_other rest


is_cyclops :: Int -> Bool
is_cyclops n =
    let s = show n
        len = length s
        mid = len `div` 2
    in odd len &&
       s !! mid == '0' &&
       all (/= '0') (take mid s ++ drop (mid + 1) s)


domino_cycle :: [(Int, Int)] -> Bool
domino_cycle [d] = snd d == fst d
domino_cycle ds  = check ds && snd (last ds) == fst (head ds)
  where
    check (d1:d2:rest) = snd d1 == fst d2 && check (d2:rest)
    check _            = True

median3 :: Ord a => a -> a -> a -> a
median3 a b c
  | (a <= b && b <= c) || (c <= b && b <= a) = b
  | (b <= a && a <= c) || (c <= a && a <= b) = a
  | otherwise = c

medians :: Ord a => [a] -> [a]
medians (a:b:c:rest) = median3 a b c : medians rest
medians [] = []

tukeys_ninther :: (Ord a, Num a) => [a] -> a
tukeys_ninther [x] = x
tukeys_ninther xs  = tukeys_ninther (medians xs)

