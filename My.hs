module My where

myLength :: [a] -> Int
myLength (a:b) = myLength b + 1
myLength [] = 0