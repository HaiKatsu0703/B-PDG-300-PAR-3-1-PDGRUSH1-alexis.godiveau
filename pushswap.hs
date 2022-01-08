import My
import Operations
import Data.List
import System.Environment
import System.Exit
import Data.Char

verifOpBis :: String -> Bool
verifOpBis x = case x of
    "rr"  -> True
    "rra" -> True
    "rrb" -> True
    "rrr" -> True
    _ -> False

verifOp :: String -> Bool
verifOp x = case x of
    "sa" -> True
    "sb" -> True
    "sc" -> True
    "pa" -> True
    "pb" -> True
    "ra" -> True
    "rb" -> True
    _ -> verifOpBis x

execOp :: [String] -> ([Int], [Int]) -> ([Int], [Int])
execOp [] l = l
execOp (x:xs) l | x == "sa" = execOp xs (sa l)
    | x == "sb" = execOp xs (sb l) | x == "sc" = execOp xs (sc l) 
    | x == "pa" = execOp xs (pa l) | x == "pb" = execOp xs (pb l)
    | x == "ra" = execOp xs (ra l) | x == "rb" = execOp xs (rb l) 
    | x == "rr" = execOp xs (rr l) | x == "rra" = execOp xs (rra l) 
    | x == "rrb" = execOp xs (rrb l) | otherwise = execOp xs (rrr l)

actionHandling :: [String] -> Bool
actionHandling [] = True
actionHandling la@(x:xs) = if verifOp x then
                                    actionHandling xs
                                else
                                    False

okKo :: [Int] -> Bool
okKo x = x == sort x

pushSwap :: [String] -> ([Int], [Int]) -> ([Int], [Int])
pushSwap (x:xs) list = execOp xs list


mySorted :: ([Int], [Int]) -> IO ()
mySorted (x, []) = if okKo x then
                        putStrLn ("OK")
                    else
                        putStr ("KO: ") >>
                        print x

main :: IO ()
main = do
    args <- getArgs
    str <- getLine
    if not (actionHandling (words str))
        then exitWith (ExitFailure 84)
    else
        mySorted (execOp (words str) (map readInt args, []))