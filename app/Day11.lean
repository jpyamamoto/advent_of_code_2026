import Aoc2026

open Std (HashSet)

abbrev Range := Int × Int × Nat
def minInt : Int := Int64.minValue.toInt
def maxInt : Int := Int64.maxValue.toInt - 1

inductive Cond where
  | Gt (n : Int) : Cond
  | Lt (n : Int) : Cond
  | None         : Cond

open Cond

inductive Instr where
  | Add (x : Int) (c : Cond) : Instr
  | Dec (x : Int) (c : Cond) : Instr

open Instr

def parse (ls : Array String) : Array Instr :=
  ls.filterMap parseLine
  where
    parseLine (s : String) : Option Instr :=
      match splitString s ' ' with
      | _ :: _ :: "acc" :: "+" :: n :: rest => some $ .Add (String.toInt! n) (parseCond rest)
      | _ :: _ :: n :: "-" :: "acc" :: rest => some $ .Dec (String.toInt! n) (parseCond rest)
      | _ => none

    parseCond : List String → Cond
    | ["if", _, ">", n] => Gt (String.toInt! n)
    | ["if", _, "<", n] => Lt (String.toInt! n)
    | _                 => None

def normalize (rs : List Range) : List Range :=
  let changes : Std.HashMap Int Int := rs.foldl (init := ∅) fun acc (lo,hi,n) =>
    let acc' := acc.insert lo (acc.getD lo 0 + n)
    acc'.insert (hi+1) (acc'.getD (hi+1) 0 - n)

  let keys := changes.keysArray.qsortOrd

  let pairs := keys.zip (keys.extract 1 keys.size) |>.foldl (init := (0,[])) fun (acc,tail) (lo,hi) =>
    let n := acc + changes[lo]!
    (n, (lo, hi - 1, n.toNat) :: tail)

  pairs.snd

def inverse (rngs : List Range) (instr : Instr) : List Range :=
  normalize $
    rngs.flatMap fun rng =>
      let (trueSubRng, falseSubRng) := splitRange (getCond instr) rng
      trueSubRng.map (applyRange instr) ++ falseSubRng
  where
    getCond : Instr → Cond
    | .Add _ c => c
    | .Dec _ c => c

    applyRange : Instr → Range → Range
    | .Add x _ , (lo,hi,n) => (lo + x, hi + x, n)
    | .Dec x _ , (lo,hi,n) => (x - hi, x - lo, n)

    splitRange : Cond → Range → (List Range) × (List Range)
    | None , rng       => ([rng] , [])
    | Lt c , (lo,hi,n) => (getRange lo (min hi (c-1)) n , getRange (max lo c) hi n)
    | Gt c , (lo,hi,n) => (getRange (max lo (c+1)) hi n , getRange lo (min hi c) n)

    getRange (lo hi : Int) (count : Nat) : List Range :=
      if lo ≤ hi then [(lo,hi,count)] else []


def part1 : Array Instr → Int :=
  Array.foldl (flip instrToFun) 2026
  where
    instrToFun : Instr → Int → Int
    | .Add x c , acc => if check c acc then x + acc else acc
    | .Dec x c , acc => if check c acc then x - acc else acc
    check : Cond → Int → Bool
    | Gt n , acc => acc > n
    | Lt n , acc => acc < n
    | None , _   => true

def part2 : Array Instr → Nat :=
  List.sum ∘ List.filterMap includes2026 ∘ Array.foldl inverse [(minInt, maxInt, 1)]
  where
    includes2026 : Range → Option Nat
    | (lo,hi,n) => if lo ≤ 2026 && 2026 ≤ hi then some n else none

def main : IO Unit := do
  let input ← IO.FS.lines "./inputs/day11.txt"
  let contents := parse input

  IO.println s!"Part 1: {part1 contents}"
  IO.println s!"Part 2: {part2 contents}" 
