module My where

myLength :: [a] -> Int
myLength (a:b) = myLength b + 1
myLength [] = 0

myTail :: [a] -> [a]
myTail (_:a) = a
myTail [] = error "The list is empty"

myTake :: Int -> [a] -> [a]
myTake i z = case (i, z) of
    (0, z) -> []
    (_,[]) -> z
    (n, i:z) -> i : myTake (n - 1) z

myDrop :: Int -> [a] -> [a]
myDrop n a 
    | n > myLength a = []
    | n <= 0 = a
    | otherwise = myDrop (n - 1) (myTail a)

myElem :: Eq a => a -> [a] -> Bool
myElem _ [] = False
myElem i z@(x:xs) = (i == x) || (myLength xs /= 0 && myElem i xs)

myFst :: (a, b) -> a
myFst (a, b) = a

readInt :: String -> Int
readInt n = read n :: Int