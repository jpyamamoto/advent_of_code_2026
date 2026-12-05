import Aoc2026
import Std.Data.Iterators.Producers.Range
import Std.Data.Iterators.Combinators.StepSize

open Array

abbrev Color := Fin 6
abbrev Bar := Unit ⊕ Color
abbrev Barcode := Array Bar

def parseColor : Char → Option Bar
  | 'r' => some (Sum.inr 0)
  | 'o' => some (Sum.inr 1)
  | 'y' => some (Sum.inr 2)
  | 'g' => some (Sum.inr 3)
  | 'b' => some (Sum.inr 4)
  | 'v' => some (Sum.inr 5)
  | '?' => some (Sum.inl ())
  | _   => none

def parse : Array String → Array Barcode :=
  map (List.toArray ∘ List.filterMap parseColor ∘ String.toList)

def validCol (bc : Barcode) (step : Nat) (pos : Nat) : Bool :=
  (pos...bc.size).iter.stepSize step
  |>.map (bc[·]?)
  |>.filterMap (·.bind Sum.getRight?)
  |>.toList
  |> allEq

def validLen (bc : Barcode) (step : Nat) : Bool :=
  (0...step).iter.all (validCol bc step)

def numInstrs (bc : Barcode) : Option Nat :=
  find? (validLen bc) ∘ (range' 1) ∘ size $ bc

def part1 : Array Barcode → Nat := sum ∘ filterMap numInstrs
def part2 : Array Barcode → Nat := part1 ∘ (#[·]) ∘ flatten

def main : IO Unit := do
  let input ← IO.FS.lines "./inputs/day04.txt"
  let contents := parse input

  IO.println s!"Part 1: {part1 contents}" 
  IO.println s!"Part 2: {part2 contents}" 
