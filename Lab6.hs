{-# LANGUAGE InstanceSigs #-}
module Lab6 (DigitalTime (..)) where

{--
    Add your functions for lab 6 below.        
    Test your code by running 'cabal test' from the lab3 directory.
--}
    
-- Modify each of the instances below so that they are implemented correctly
-- according to the description in the lab.
data DigitalTime = DigitalTime (Int, Int, Int)

instance Show DigitalTime where
  show (DigitalTime (h, m, s)) = 
    let pad n = if n < 10 then '0': show n else show n
    in "<" ++ pad h ++ ":" ++ pad m ++ ":" ++ pad s ++ ">"  
  
instance Eq DigitalTime where
  (DigitalTime (h1,m1,s1)) == (DigitalTime (h2, m2, s2))= h1==h2 && m1==m2 && s1==s2

instance Ord DigitalTime where
 (DigitalTime (h1, m1, s1)) <= (DigitalTime (h2, m2, s2))
   | h1 < h2 = True
   | h1 > h2 = False
   | m1 < m2 = True
   | m1 > m2 = False
   | otherwise = s1 <= s2

    
instance Num DigitalTime where
  (DigitalTime (h1, m1, s1)) + (DigitalTime (h2, m2, s2)) = 
    let s = s1 + s2
        carryM = s `div` 60
        s' = s `mod` 60

        m = m1 + m2 + carryM
        carryH = m `div` 60
        m' = m `mod` 60

        h = h1 + h2 + carryH
        h' = ((h - 1) `mod` 12) + 1
    in DigitalTime(h', m', s')
  (DigitalTime (h1, m1, s1)) - (DigitalTime (h2, m2, s2)) = 
    let sTemp = s1 - s2
        (s', borrowM)= if sTemp < 0 then (sTemp + 60, 1) else (mTemp, 0)

        mTemp = m1 - m2 - borrowM
        (m', borrowH) =  if mTemp < 0 then (mTemp + 60, 1) else (mTemp, 0)

        hTemp = h1 - h2 - borrowH
        h' = ((hTemp - 1) `mod` 12)+1
    in DigitalTime(h',m',s')
  fromInteger n = 
    let total = fromInteger n 
        h = total `div` 3600
        r1 = total `mod` 3600
        m = r1 `div` 60
        s = r1 `mod` 60
    in DigitalTime(h,m,s)
