import Std.Data.HashMap.Basic

def Occurences := Std.HashMap Nat Nat

def countOccurence (acc : Occurences) (x : Nat) : Occurences :=
  acc.insert x (acc.getD x 0 + 1)

def getCommon (cmp : Nat -> Nat -> Bool) (count : Nat) (acc : Occurences) : List Nat :=
  (((acc.toList.mergeSort (fun a b => cmp a.snd b.snd)).take count).map (fun a => a.fst))

def getDigitNumber (s : String) : Nat := s.toNat?.getD 0

def solveDay01 : IO Unit := do
  let nums <- Array.map getDigitNumber <$> IO.FS.lines "./data/day01.txt"
  let occs := Array.foldl countOccurence Std.HashMap.emptyWithCapacity nums
  IO.println ("Part1:", List.prod (getCommon (. >= .) 3 occs))
  IO.println ("Part2:", List.prod (getCommon (. < .) 3 occs))


-- Or in Haskell
-- product.take 3.map fst.Data.List.sortBy(\(_, a) (_, b) -> compare a b).Data.IntMap.toList.foldl(\acc x -> Data.IntMap.alter(\prev -> Just (maybe 1 (+1) prev)) x acc)mempty.map(read @Int).lines <$> readFile "data/day01.txt"
