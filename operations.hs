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
sc (la, []) = sa (la, [])
sc (la, [y]) = sa (la, [y])
sc ([x], lb) = rb ([x], lb)
sc ([], lb) = rb ([], lb)
sc (xa:xb:xs, ya:yb:ys) = sa (sb(xa:xb:xs, ya:yb:ys))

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

ra :: ([Int], [Int]) -> ([Int], [Int])
ra ([], lb) = ([], lb)
ra ([x], lb) = ([x], lb)
ra (x:xs, lb) = (xs ++ [x], lb)

rb :: ([Int], [Int]) -> ([Int], [Int])
rb (la, []) = (la, [])
rb (la, [y]) = (la, [y])
rb (la, y:ys) = (la, ys ++ [y])

rr :: ([Int], [Int]) -> ([Int], [Int])
rr ([], []) = ([], [])
rr ([], lb) = rb ([], lb)
rr (la, []) = ra (la, [])
rr (la, [y]) = (la, [y])
rr ([x], lb) = ([x], lb)
rr (xa:xb:xs, ya:yb:ys) = ra (rb(xa:xb:xs, ya:yb:ys))

rra :: ([Int], [Int]) -> ([Int], [Int])
rra ([], lb) = ([], lb)
rra (x:xs, lb) = (myDrop (myLength (x:xs) - 1) (x:xs) ++
                myTake (myLength (x:xs)- 1)  (x:xs), lb)

rrb :: ([Int], [Int]) -> ([Int], [Int])
rrb ([], lb) = ([], lb)
rrb (x:xs, lb) = (myDrop (myLength (x:xs) - 1) (x:xs) ++
                myTake (myLength (x:xs)- 1)  (x:xs), lb)
