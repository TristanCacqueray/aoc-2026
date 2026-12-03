structure Grid (α : Type) where
  height : Nat
  width  : Nat
  data   : Vector (Vector α width) height
deriving Repr

def isTree (g : Grid Char) (x y : Nat)
  -- proofs that coordinate are in bound:
  (w : x < g.width := by omega) (h : y < g.height := by omega) :=
  g.data[y][x] == '#'

def isSquare (g : Grid Char) (x y s : Nat)
  -- proofs that square is in bound:
  (hs : s > 0 := by omega) (w : x + s < g.width := by omega) (h : y + s < g.height := by omega) :=
  isTree g x y && isTree g (x + s) y && isTree g (x + s) (y + s) && isTree g x (y + s)

def countSquare (g : Grid Char) : Nat :=
  Fin.foldl g.height (fun acc row =>
    Fin.foldl g.width (fun count col =>
      let maxSize := min (g.width - col) (g.height - row)
      Fin.foldl (maxSize - 1) (fun total size =>
         if isSquare g col.val row.val (size.val + 1) then total + 1 else total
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
  IO.println ("Part1: ", countSquare grid)
#eval solve
