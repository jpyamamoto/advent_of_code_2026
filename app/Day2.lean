import Aoc2026

-- red (r)
-- orange (o)
-- yellow (y)
-- green (g)
-- blue (b)
-- violet (v)

abbrev Inst := Fin 6

def parseChar : Char → Option Inst
  | 'r' => some 0
  | 'o' => some 1
  | 'y' => some 2
  | 'g' => some 3
  | 'b' => some 4
  | 'v' => some 5
  | _ => none

def parse : String → List Inst :=
  List.filterMap parseChar ∘ String.toList

def simulate (instrs : List Inst) : Nat :=
  List.zipWith (fun p d => 
  let steps := (d - p).toNat
  if steps = 0 then 6 else steps
  ) instrs instrs.tail |> List.sum

def part1 : List Inst → Nat := simulate

def countInsts : List Inst → List (Inst × Nat) :=
  List.map (fun (i, c) => (i, (c - 1) * 6)) 
  ∘ Std.HashMap.toList
  ∘ countOccurrences

def part2 (insts : List Inst) : Nat :=
  let steps := countInsts insts

  let transitions := 
    List.mergeSort (List.map Prod.fst steps.tail) (· > ·)
    |> (0 :: ·)
    |> simulate

  (steps.map Prod.snd).sum + transitions

def main : IO Unit := do
  let input ← IO.FS.readFile "./inputs/day02.txt"
  let contents := (0 :: parse input)

  IO.println s!"Part 1: {part1 contents}" 
  IO.println s!"Part 2: {part2 contents}" 
