def examples := [
  ("rgbrgbrgbr", "rgb"),
  ("?rv", "vr"),
  ("o??v???y", "ovyvo"),
  ("??bg?v??", "bvbg"),
  ("??b?????", "b"),
  ("???", "b"),
]

def sameColor? : Char -> Char -> Option Char
    | c, '?' | '?', c => some c
    | a, b => if a == b then some a else none

def codeRepeat? (code : List Char) (len : Nat) : Option (List Char) := Id.run do
  let mut solution := (code.take len).toArray
  for i in [0:code.length] do
    match sameColor? solution[i % len]! code[i]! with
      | none => return none
      | some c => solution := solution.set! (i % len) c
  return some solution.toList

def reduceCode (code : List Char) : List Char :=
  (List.range' 1 (code.length - 1)).findSome? (codeRepeat? code) |>.getD code

def codeLength (code : String) : Nat := (reduceCode code.toList).length

def solve := do
  let codes <- IO.FS.lines "data/day04.txt"
  IO.println ("Part1:", (codes.map codeLength).sum)
  IO.println ("Part2:", codeLength (String.join codes.toList))
#eval solve

def testReduce :=
  examples.forM (fun (code,  res) =>
    IO.println ("Test1:" ++ code, res, reduceCode code.toList))
-- #eval testReduce
