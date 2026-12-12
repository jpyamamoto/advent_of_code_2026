import Aoc2026

structure Instr where
  seed  : Array Char
  seedL : Nat
  start : Nat
  len   : Nat
  deriving Repr

def parse (ls : Array String) : Instr :=
  if let #[l₁,l₂,l₃] := ls then
    let s := l₁.trimAsciiEnd.split ": " |>.toList |>.getD 1 "" |>.toString
    let i := l₂.trimAsciiEnd.split ": " |>.toList |>.getD 1 "" |>.toNat!
    let l := l₃.trimAsciiEnd.split ": " |>.toList |>.getD 1 "" |>.toNat!
    {seed := s.chars.toArray, seedL := s.length, start := i, len := l}
  else
    {seed := #[], seedL := 0, start := 0, len := 0}

def triangular (n : Nat) : Nat := (n * (n + 1)) / 2
def index (n : Nat) : Nat := (Nat.sqrt ((8 * n) - 1) + 1) / 2

partial def getCharAt (i : Instr) (n : Nat) : Char :=
  if n ≤ i.seedL then
    (i.seed)[n-1]!
  else
    let block := index (n - i.seedL)
    let blockMax := triangular block
    let offset := blockMax - (n - i.seedL)
    getCharAt i (index (n - i.seedL) + offset)

def part1 (i : Instr) : String :=
  (i.start...(i.start + i.len)).toList.map (getCharAt i ·) |> String.ofList

def part2 (i : Instr) : String :=
  part1 ({i with start := i.start + 100000000000000})

def main : IO Unit := do
  let input ← IO.FS.lines "./inputs/day08.txt"
  let contents := parse input

  IO.println s!"Part 1: {part1 contents}"
  IO.println s!"Part 2: {part2 contents}" 
