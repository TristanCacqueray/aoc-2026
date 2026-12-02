import Std.Data.HashMap

def colors := "roygbv".toList

-- Compute every distances
def waypointDistances : Std.HashMap (Char × Char) Nat :=
  let comb := colors.flatMap fun c => (colors.map ((c, .)))
  let dist (pos : Char) (dest : Char) : Nat :=
    let nexts := (colors ++ colors).drop (colors.idxOf pos + 1)
    nexts.idxOf dest + 1
  let xs := comb.map (fun x => (x, dist x.fst x.snd))
  Std.HashMap.ofList xs

-- Part 1:
def evalProg :=
  let rec go (pos : Char) (acc : Nat) (prog : List Char): Nat :=
    match prog with
    | [] => acc
    | next :: rest => go next (acc + waypointDistances.getD (pos, next) 0) rest
  go 'r' 0

-- Part 2:
def progWayPoints (prog : List Char) : Std.HashMap Char Nat :=
  let add acc c := acc.alter c (fun opt => some (opt.getD 0 + 1))
  prog.foldl add Std.HashMap.emptyWithCapacity

def furtherest (pos : Char) : List Char :=
  let froms := waypointDistances.toList.filter (fun a => a.fst.fst == pos)
  let dists := froms.mergeSort (fun a b => a.snd >= b.snd)
  dists.map (fun a => a.fst.snd)

theorem hm_erase_member_reduce_size
    {hm : Std.HashMap Char Nat} {c : Char} (h : c ∈ hm) :
    (hm.erase c).size < hm.size := by
  have herase : (hm.erase c).size = hm.size - 1 := by
    simp [Std.HashMap.size_erase, h]
  -- prove that 0 < hm.size:
  have hlen : hm.keys.length = hm.size := by
    simp [Std.HashMap.length_keys]
  have hmem : c ∈ hm.keys := by
    simp [Std.HashMap.mem_keys, h]
  have hpos : 0 < hm.keys.length := List.length_pos_of_mem hmem
  -- rw [herase]
  -- rw [hlen] at hpos
  -- exact Nat.sub_lt hpos Nat.zero_lt_one
  omega

def rearrange (prog : List Char) : List Char :=
  let rec go (remaining : List Char) (hm : Std.HashMap Char Nat) (acc : List Char) : List Char :=
    match remaining.find? (hm.contains ·) with
    | none => acc.reverse
    | some c =>
      if proof_membership : c ∈ hm then
        go (furtherest c) (hm.erase c) (List.replicate hm[c] c ++ acc)
      else
        acc.reverse
  termination_by hm.size
  decreasing_by exact hm_erase_member_reduce_size proof_membership
  go (furtherest 'r') (progWayPoints prog) []

def testPart1 :=
  [("obbvb", 16), ("roygbv", 11), ("vbgyor", 30), ("vvvvvv", 35)].forM (fun (prog,  res) =>
    IO.println ("Test1:" ++ prog, res, evalProg prog.toList))
#eval testPart1

def testPart2 :=
  [("rybryb", "rrbbyy", 32), ("vrvbvg", "rvvvbg", 33), ("roygbvroygbvroygbv", "rrrvvvbbbgggyyyooo", 103)].forM (fun (prog, n, res) =>
    let new := rearrange prog.toList
    IO.println ("Test2:" ++ prog, n, String.ofList new, res, evalProg new))
#eval testPart2

def solve := do
  let prog <- String.toList <$> IO.FS.readFile "data/day02.txt"
  IO.println ("Part1: ", evalProg prog)
  IO.println ("Part2: ", evalProg (rearrange prog))
#eval solve
