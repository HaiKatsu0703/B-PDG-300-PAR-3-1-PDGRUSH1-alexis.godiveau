import My

sa :: ([Int], [Int]) -> ([Int], [Int])
sa ([], lb) = ([], lb)
sa ([x], lb) = ([x], lb)
sa (x:y:xs, lb) = (y:x:xs, lb)

sb :: ([Int], [Int]) -> ([Int], [Int])
sb (la, []) = (la, [])
sb (la, [y]) = (la, [y])
sb (la, x:y:xs) = (la, y:x:xs)