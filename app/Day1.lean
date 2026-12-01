import Aoc2026
import Std.Data.HashMap.Basic
import Std.Data.HashMap.AdditionalOperations

def parse : Array String → Array Nat :=
  Array.reduceOption ∘ Array.map String.toNat?

def countOccurrences (contents : Array Nat) : Array (Nat × Nat) :=
  open Std (HashMap) in
  let groups := contents.groupByKey id 
  let counts := HashMap.map (fun _ => Array.size) groups
  counts.toArray

def prodOfNSnd (values : Array (Nat × Nat)) (n : Nat) (comp : Nat → Nat → Bool) : Nat :=
  let sorted := values.qsort (fun (_k1, n1) (_k2, n2) => comp n1 n2)
  sorted.take n |> Array.map Prod.fst |> Array.prod

def part1 (contents : Array Nat) : Nat :=
  prodOfNSnd (countOccurrences contents) 3 (· > ·)

def part2 (contents : Array Nat) : Nat :=
  prodOfNSnd (countOccurrences contents) 3 (· < ·)

def main : IO Unit := do
  let input ← IO.FS.lines "./inputs/day01.txt"
  let contents := parse input
  IO.println s!"Part 1: {part1 contents}" 
  IO.println s!"Part 2: {part2 contents}" 
