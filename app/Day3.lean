import Aoc2026

abbrev Map := Array (List Nat)
abbrev Point := Nat × Nat

def parseChar : Char × Nat → Option Nat
  | ('#', x) => some x
  | _ => none

def parse : Array String → Map :=
  Array.map (List.filterMap parseChar ∘ List.zipIdx ∘ String.toList)

def horVerts : Point → Map → List Point
  | (x,y) , rows => rows[y]?.getD [] |> List.filter (·>x) |> List.map (·,y)

def skwdVerts : Point → Map → List Point
  | (x,y) , rows => 
    (rows.zipIdx[y:]).toList
    |> List.flatMap (fun (cols, y') => List.filterMap (Option.map (·,y') ∘ Option.guard (·>x)) cols) 

def rotate : Point → Point → Option Point
  | (x₁, y₁) , (x₂, y₂) =>
      let dy := y₂ - y₁
      if dy > x₂ then none else some (x₂ - dy , (y₂ + x₂) - x₁)

def completeSqr : Point → Point → List Point
  | p₁ , p₂ => 
    let p₃ := rotate p₁ p₂
    List.filterMap id [p₃, p₃.bind (rotate p₂ ·)]

def hasTree : Array (List Nat) → Point → Bool
  | rows , (x, y) => (rows[y]?.map (List.contains · x)).getD false

def hasSquare (rows : Map) (v₁ : Point) (v₂ : Point) : Bool :=
  if let [v₃, v₄] := completeSqr v₁ v₂ then hasTree rows v₃ && hasTree rows v₄ else false

def squaresInRow (rows : Array (List Nat)) : (Point → Map → List Point) → List Nat × Nat → Nat
  | getSndVerts , (xs, y) => 
    List.sum $ List.map (fun x =>  List.countP (hasSquare rows (x,y)) (getSndVerts (x,y) rows)) xs

def computeWith (getSndVerts : Point → Map → List Point) (rows : Map) : Nat :=
    let rowsIdx := Array.zipIdx rows
    Array.sum $ Array.map (fun r => squaresInRow rows getSndVerts r) rowsIdx

def part1 : Map → Nat := computeWith horVerts
def part2 : Map → Nat := computeWith skwdVerts

def main : IO Unit := do
  let input ← IO.FS.lines "./inputs/day03.txt"
  let contents := parse input

  IO.println s!"Part 1: {part1 contents}" 
  IO.println s!"Part 2: {part2 contents}" 
