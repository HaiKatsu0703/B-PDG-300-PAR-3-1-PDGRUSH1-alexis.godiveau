import My

sa :: ([Int], [Int]) -> ([Int], [Int])
sa ([], lb) = ([], lb)
sa ([x], lb) = ([x], lb)
sa (x:y:xs, lb) = (y:x:xs, lb)

sb :: ([Int], [Int]) -> ([Int], [Int])
sb (la, []) = (la, [])
sb (la, [y]) = (la, [y])
sb (la, x:y:xs) = (la, y:x:xs)

sc :: ([Int], [Int]) -> ([Int], [Int])
sc ([], []) = ([], [])
sc (xa:ya:xs, []) = (ya:xa:xs, [])
sc ([], xb:yb:xs) = ([], yb:xb:xs)
sc (la, [y]) = (la, [y])
sc ([x], lb) = ([x], lb)
sc (xa:ya:xs, xb:yb:ys) = (ya:xa:xs, yb:xb:ys)

pa :: ([Int], [Int]) -> ([Int], [Int])
pa ([], []) = ([], [])
pa (la, []) = (la, [])
pa ([], x:xs) = ([x], xs)
pa (xa:xs, xb:yb) = (xb:xa:xs, yb)

pb :: ([Int], [Int]) -> ([Int], [Int])
pb ([], []) = ([], [])
pb ([], lb) = ([], lb)
pb (x:xs, []) = (xs, [x])
pb (xa:xs, xb:yb) = (xs, xa:xb:yb)