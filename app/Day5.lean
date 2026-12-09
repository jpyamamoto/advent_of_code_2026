import Aoc2026
import Std.Data.HashSet.Basic

inductive Instr where
  | App (n : Nat)           : Instr
  | Mul (n : Nat)           : Instr
  | Div (n : Nat)           : Instr
  | Rep (n : Nat) (m : Nat) : Instr
  | Oct                     : Instr
  | Bck                     : Instr
  deriving Repr

open Instr

abbrev Action := Nat → Nat

def parseInstr (s : String) : Instr :=
  match (s.trimAsciiEnd.replace (fun c => c == '[' || c == ']') "") with
    | "bksp" => Bck
    | "oct" => Oct
    | s => match s.toList with
      | '*' :: c => Mul (String.ofList c |>.toNat?.getD 0)
      | '/' :: c => Div (String.ofList c |>.toNat?.getD 0)
      | _ => if let (n :: m :: _) := s.split "->" |>.map (·.toNat?.getD 0) |>.toList then
          Rep n m
        else
          App (s.toNat?.getD 0)

def parse (s : String) : List Instr :=
  s.split " " |>.map (·.toString) |>.toList |> List.map parseInstr

def toOctalNat : Nat → Nat
  | 0 => 0
  | n + 1 => ((n + 1) % 8) + 10 * toOctalNat ((n + 1) / 8)
termination_by n => n

def toAction : Instr → Action
  |  App n   , x => x * 10 + n
  | .Mul n   , x => x * n
  | .Div n   , x => x / n
  |  Rep n m , x => (toString x).replace (toString n) (toString m) |>.toNat?.getD 0
  |  Oct     , x => toOctalNat x
  |  Bck     , x => x / 10

def triplets {α : Type} (xs : List α) : List (α × α × α) :=
  xs.flatMap fun x => xs.flatMap fun y => xs.map fun z => (x, y, z)

def apply : (Action × Action × Action) → Nat
  | (f, g, h) => f ∘ g ∘ h $ 0

def validNexts (actions : List Action) (x : Nat) : List Nat :=
  actions.filterMap (Option.guard (· ≤ 9999) ∘ (· $ x))

partial def bfs 
  (next : Nat → List Nat)
  (queue : Std.Queue Nat)
  (visited : Std.HashSet Nat) : Std.HashSet Nat :=
  match queue.dequeue? with
  | .some (x , queue) =>
    let toVisit := (next x).filter (!visited.contains ·)
    let visited' := visited.insertMany toVisit
    let queue' := queue.enqueueAll toVisit
    Std.HashSet.insert (bfs next queue' visited') x
  | _ => visited

def part1 : List Action → Nat :=
  List.sum ∘ Std.HashSet.toList ∘ Std.HashSet.ofList ∘ List.map apply ∘ triplets

def part2 (acts : List Action) : Nat :=
  List.sum ∘ Std.HashSet.toList $ bfs (validNexts acts) (⟨ [0], []⟩) (Std.HashSet.emptyWithCapacity)

def main' : IO (List Instr) := do
  let input ← IO.FS.readFile "./inputs/day05.txt"
  let contents := parse input
  return contents

def main : IO Unit := do
  let input ← IO.FS.readFile "./inputs/day05.txt"
  let contents := List.map toAction $ parse input

  IO.println s!"Part 1: {part1 contents}" 
  IO.println s!"Part 2: {part2 contents}" 

#eval main
