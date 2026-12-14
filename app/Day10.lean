import Aoc2026

abbrev Matrix α := Array (Array α)

inductive Tile where
  | Path    : Tile
  | Crystal : Tile
  | Shelter : Tile
  deriving Repr, Inhabited, BEq

open Tile

def parseLine : String → Array Tile × List Nat × List Nat :=
  Prod.map List.toArray id ∘ List.foldr parseTile (∅,∅,∅) ∘ List.zipIdx ∘ String.toList
  where
    parseTile : Char × Nat → List Tile × List Nat × List Nat → List Tile × List Nat × List Nat
    | (c,n), (ts, rs, ss) =>
      match c with
      | '.' => (Path :: ts, rs, ss) 
      | 'S' => (Shelter :: ts, rs, n :: ss)
      | '#' => (Crystal :: ts, rs, ss)
      | _   => (Path :: ts, n :: rs, ss)

def parseSection : Array String → Matrix Tile × List Point × List Point :=
  Prod.map id (Prod.map posToPoints posToPoints ∘ Array.unzip)
  ∘ Array.unzip
  ∘ Array.map parseLine
  where
    posToPoints : Array (List Nat) → List Point :=
      Array.foldl (· ++ ·) [] ∘ (Array.map (fun (xs,y) => xs.map (·,y)) ∘ Array.zipIdx)

def parse : Array String → List (Matrix Tile × List Point × List Point) :=
  List.map (parseSection ∘ List.toArray) ∘ List.splitOn "" ∘ Array.toList

def solveSection (g : Matrix Tile) (robots : List Point) : Nat :=
  List.sum $ robots.map findShelter
  where
    findShelter (r : Point) : Nat :=
      @bfs (Point × Nat) Point Nat _ _
        Prod.fst
        Prod.snd
        next
        (fun ((x,y),_) => g[y]![x]! == Shelter)
        [(r,0)]
      |> Prod.fst
      |> Option.map Prod.snd
      |>.getD 0

    next : Point × Nat → List (Point × Nat)
    | ((x,y), d) =>
      []
      |> (fun ps => if 0 < x then ((x-1,y),d+1) :: ps else ps)
      |> (fun ps => if x+1 < g[y]!.size then ((x+1,y),d+1) :: ps else ps)
      |> (fun ps => if 0 < y && x < g[y-1]!.size then ((x,y-1),d+1) :: ps else ps)
      |> (fun ps => if y+1 < g.size && x < g[y+1]!.size then ((x,y+1),d+1) :: ps else ps)
      |> List.filter (fun ((x,y),_) => g[y]![x]! != Crystal)

inductive Dir where
  | Up    : Dir
  | Down  : Dir
  | Left  : Dir
  | Right : Dir
  deriving BEq, Hashable

open Dir

def move : Dir → Point → Point
  | Up    , (x,y) => (x,y-1)
  | Down  , (x,y) => (x,y+1)
  | Left  , (x,y) => (x-1,y)
  | Right , (x,y) => (x+1,y)

def moveIfValid (g : Matrix Tile) (d : Dir) (p : Point) : Point :=
  let (x,y) := move d p
  if g[y]![x]! != Crystal then (x,y) else p

def distToCloserShelter (g : Matrix Tile) (ss : List Point) : Std.HashMap Point Nat :=
  Prod.snd $ @bfs (Point × Nat) Point Nat _ _
    Prod.fst
    Prod.snd
    (fun ⟨p,d⟩ => neighbours g p |>.map (· , d+1))
    (Function.const _ false)
    (ss.map (·,0))
  where
    neighbours : Matrix Tile → Point → List Point
    | g , p => [Up,Down,Left,Right].map (moveIfValid g · p)

def solveBroadcastSection (g : Matrix Tile) (robots : List Point) (shelters : List Point) : Nat :=
  let dists : Std.HashMap Point Nat := distToCloserShelter g shelters
  @aStar (Dir × List Point) _ _ 
         (fun (_,rs) => allDirs.map (fun d => (d, rs.map (moveIfValid g d))))
         (fun (_,rs) => rs.map (fun p => dists.getD p 0) |>.max!)
         (fun (_,rs) => rs.all (fun (x,y) => g[y]![x]! == Shelter))
         (allDirs.map (·,robots))
  |>.getD 0
  where
    allDirs := [Up,Down,Left,Right]

def part1 : List (Matrix Tile × List Point × List Point) → Nat :=
  List.prod ∘ List.map (fun (g,(rs,_)) => solveSection g rs)

def part2 : List (Matrix Tile × List Point × List Point) → Nat :=
  List.prod ∘ List.map (fun (g,(rs,ss)) => solveBroadcastSection g rs ss)

def main : IO Unit := do
  let input ← IO.FS.lines "./inputs/day10.txt"
  let contents := parse input

  IO.println s!"Part 1: {part1 contents}" 
  IO.println s!"Part 2: {part2 contents}" 
