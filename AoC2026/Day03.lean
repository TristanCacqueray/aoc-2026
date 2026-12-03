structure Grid (α : Type) where
  height : Nat
  width  : Nat
  data   : Vector (Vector α width) height
deriving Repr

def isTree (g : Grid Char) (x y : Nat)
    -- proofs that coordinate are in bound:
    (w : x < g.width := by omega) (h : y < g.height := by omega) :=
  g.data[y][x] == '#'

def isSquare (g : Grid Char) (x y dx dy : Nat)
    -- proofs that square is in bound:
    (hx1 : dy ≤ x := by omega)
    (hx2 : x + dx < g.width := by omega)
    (hy  : y + dx + dy < g.height := by omega) : Bool :=
  isTree g x y && isTree g (x + dx - dy) (y + dx + dy) &&
  isTree g (x + dx) (y + dy) &&
  isTree g (x - dy) (y + dx)

def countSquare (g : Grid Char) (rotated : Bool) : Nat :=
  -- for every row
  Fin.foldl g.height (fun acc y =>
    -- for every height
    Fin.foldl g.width (fun count x =>
      let maxDx := min (g.width - 1 - x) (g.height - 1 - y)
      -- for every size
      Fin.foldl (maxDx) (fun totalX k =>
        let dx := k.val + 1
        if rotated
          then
            let maxDy := min x.val (g.height - 1 - y - dx)
            -- for every rotation
            Fin.foldl (maxDy + 1) (fun totalY dy =>
              if isSquare g x y dx dy then totalY + 1 else totalY
            ) totalX
           else
             if isSquare g x y dx 0 then totalX + 1 else totalX
      ) count
    ) acc
  ) 0

def parsePuzzle (input : String) : Grid Char :=
  let parseLine (width : Nat) (line : Array Char) : Option (Vector Char width) :=
    if w : line.size = width then some (Vector.mk line w) else none
  let mkGrid (puzzle : Array (Array Char)) : Option (Grid Char) := do
    let firstLine <- puzzle[0]?
    let width := firstLine.size
    let lines <- puzzle.mapM (parseLine width)
    let height := lines.size
    some (Grid.mk height width lines.toVector)
  let puzzle := input.lines.toArray.map (fun x => x.chars.toArray)
  (mkGrid puzzle).getD (Grid.mk 0 0 #v[])

def solve := do
  let grid <- parsePuzzle <$> IO.FS.readFile "data/day03.txt"
  IO.println ("Part1: ", countSquare grid false)
  IO.println ("Part1: ", countSquare grid true)
#eval solve
