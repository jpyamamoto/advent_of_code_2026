import Aoc2026
import Std.Data.HashMap

inductive Hint where
  | At (p : PointI)                    : Hint
  | Offset (p : PointI) (ref : String) : Hint
  | Between (ref₁ ref₂ : String)       : Hint
  deriving Repr, Inhabited

open Hint

def parsePoint (s : String) : Option (Int × Int) :=
  match splitString (s.replace '+' "") ',' with
  | [x,y] => do
    let x' ← x.toInt?
    let y' ← y.toInt?
    return (x', y')
  | _ => none

def parseHint (s : String) : Option (String × Hint) :=
  match splitString s ' ' with
  | [name, _, "at", p] => do
    let point ← parsePoint p
    return (name, At point)
  | [name, _, diff, "from", ref] => do
    let offset ← parsePoint diff
    return (name, Offset offset ref)
  | [name, _, "between", ref₁, _, ref₂] => some (name, Between ref₁ ref₂)
  | _ => none

def parse : Array String → Array (String × Hint) := Array.filterMap parseHint

partial def part1 (hs : Array (String × Hint)) : PointI :=
  Prod.fst $ go "SHOVEL" ∅
  where
    hints : Std.HashMap String Hint := Std.HashMap.ofArray hs
    go (n : String) (visited : Std.HashMap String PointI) : PointI × Std.HashMap String PointI :=
      if h : n ∈ visited then
        (visited[n]'h, visited)
      else
        match hints[n]! with
        | At p => (p, visited.insert n p)
        | Offset o r =>
          let (p, visited') := go r visited
          let p' := p + o
          (p', visited'.insert n p')
        | Between r s =>
          let (pr, visited')  := go r visited
          let (ps, visited'') := go s visited'
          let p := (pr + ps) / (2 : Int)
          (p, visited''.insert n p)

def intToStr (n : Int) : String :=
  if n < 0 then
    s!"(- {Int.natAbs n})"
  else
    toString n

def hintToSmt : String × Hint → String
  | (k,h) =>
    match h with
    | At (x,y) => s!"(assert (= l_{k}_x {intToStr x}))\n(assert (= l_{k}_y {intToStr y}))"
    | Offset (x,y) r => s!"(assert (= l_{k}_x (+ l_{r}_x {intToStr x})))\n(assert (= l_{k}_y (+ l_{r}_y {intToStr y})))"
    | Between r s => s!"(assert (= (* 2 l_{k}_x) (+ l_{r}_x l_{s}_x)))\n(assert (= (* 2 l_{k}_y) (+ l_{r}_y l_{s}_y)))"

def parseZ3 (s : String) : PointI :=
  match s.split (fun c => c == ' ' || c == ')' || c == '.') |>.toList with
  | [_,x,_,_,_,y,_,_,_] => (String.toInt! x.toString, String.toInt! y.toString)
  | _ => (0,0)

-- Sorry, I'm to lazy to do this.
-- Calling Z3...
def part2 (hs : Array (String × Hint)) : IO PointI := do
  let names : Std.HashSet String := hs.foldl (fun acc (k,h) => match h with
    | At _ => acc.insert k
    | Offset _ r => acc.insertMany [k, r]
    | Between r s => acc.insertMany [k, r, s]
  ) ∅
  let consts := names.toList.map (fun n => s!"(declare-const l_{n}_x Real)\n(declare-const l_{n}_y Real)")
  let rules := hs.map hintToSmt
  let suffix := "\n(check-sat)\n(get-value (l_X_x l_X_y))"

  let smtQuery := "\n".intercalate consts ++ "\n" ++ "\n".intercalate rules.toList ++ suffix
  let file := "./day07.smt2"

  IO.FS.writeFile file smtQuery
  let out ← IO.Process.output { cmd := "z3", args := #[file] }

  return (parseZ3 out.stdout)

def main : IO Unit := do
  let input ← IO.FS.lines "./inputs/day07.txt"
  let contents := parse input
  let p2 ← part2 contents

  IO.println s!"Part 1: {part1 contents}" 
  IO.println s!"Part 2: {p2}" 

#eval main
