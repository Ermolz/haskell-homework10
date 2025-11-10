{-# OPTIONS_GHC -Wall #-}
module Yermolovych10 where 

type Linear   = [Row]
type Row      = [Rational]
type Solution = Maybe (Maybe Row)
-- Система рівнянь не має розвязків      => Nothing 
-- Система рівнянь має безліч розвязків  => Just Nothing 
-- Система рівнянь має один розвязок     => Just(Just [Rational]) 

-- Задача 1 -----------------------------------------
testing :: Linear -> Row -> Bool
testing le sol = all checkEq le
  where
    checkEq row = sum (zipWith (*) (init row) sol) == last row

-- Задача 2.a -----------------------------------------
isSimple :: Linear -> Bool
isSimple [] = False
isSimple le = all simpleRow le
  where
    simpleRow r
      | length r == 1 = True
      | otherwise     = any (/= 0) (init r)

-- Задача 2.b -----------------------------------------
solveSimple :: Linear -> Solution
solveSimple [] = Just (Just [])
solveSimple [r] =
  case dropWhile (== 0) (init r) of
    []      -> Nothing
    [x]     -> if x /= 0 then Just (Just [last r / x]) else Nothing
    (x:xs)  -> if x /= 0 && not (null xs) then Just Nothing else Nothing
solveSimple _ = Nothing

-- Задача 3.a -----------------------------------------
findRow :: Linear -> Maybe Int
findRow = go 1
  where
    go _ [] = Nothing
    go i (r:rs)
      | not (null r) && head r /= 0 = Just i
      | otherwise                   = go (i + 1) rs

-- Задача 3.b -----------------------------------------
exchangeRow :: [a] -> Int -> [a]
exchangeRow [] _ = []
exchangeRow xs i
  | i <= 1 || i > length xs = xs
  | otherwise               = (xs !! (i - 1)) : take (i - 1) xs ++ drop i xs

-- Задача 4.a -----------------------------------------
forwardStep :: Row -> Linear -> Linear
forwardStep [] _ = []
forwardStep _ [] = []
forwardStep fs rs =
  [ let a  = head row
        b  = last row
        ah = head fs
        bh = last fs
        factor = a / ah
    in zipWith (-) (drop 1 row) (map (* factor) (drop 1 fs)) ++ [b - factor * bh]
  | row <- rs
  ]

-- Задача 4.b -----------------------------------------
reverseStep :: Row -> Solution -> Solution
reverseStep _ Nothing = Nothing
reverseStep _ (Just Nothing) = Just Nothing
reverseStep fs (Just (Just xs)) =
  let a1  = head fs
      as  = init (tail fs)
      b   = last fs
      val = (b - sum (zipWith (*) as xs)) / a1
  in Just (Just (val : xs))

-- Задача 5 -----------------------------------------
gauss :: Linear -> Solution
gauss [] = Just (Just [])
gauss le
  | isSimple le = solveSimple le
  | otherwise   =
      case findRow le of
        Nothing ->
          let next = map (drop 1) le
          in case gauss next of
               Nothing -> Nothing
               _       -> Just Nothing
        Just i ->
          let le'  = exchangeRow le i
          in case le' of
               []     -> Just (Just [])
               (fs:rs) ->
                 let next = forwardStep fs rs
                 in case gauss next of
                      Nothing          -> Nothing
                      Just Nothing     -> Just Nothing
                      Just (Just sol)  -> reverseStep fs (Just (Just sol))

-------------------------------------------------------
test1, test2, test3, test4 :: Linear
test1 = [[6,1,2,21], [4,-6,16,2], [3,8,1,2]]
test2 = [[5,4,-2,3,11],[1,2,4,1,35],[6,6,2,4,46]]
test3 = [[2,3,4],[4,6,4]]
test4 = [[0,1,2,21], [0,-6,6,2], [2,2,1,2]]

row1, row2 :: Row 
row1 = [62/15, -17/15, -4/3]
row2 = [3,5,4]

res1, res2, res3 :: Solution
res1 = Just (Just row1) 
res2 = Just Nothing
res3 = Nothing

