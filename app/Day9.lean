import Aoc2026

-- This day was exhausting...
-- So, sorry about the unreadable mess.
-- I'll leave it like this, no time to make it pretty.

inductive Tile where
  | Ob : Tile
  | Dm : Tile
  | Vr : Tile
  | Hr : Tile
  | UR : Tile
  | UL : Tile
  | DR : Tile
  | DL : Tile
  deriving Repr, Inhabited, BEq

open Tile

abbrev Matrix α := Array (Array α)

def parseTile : Char → Tile
  | '#' => Ob
  | '.' => Dm
  | '|' => Vr
  | '-' => Hr
  | 'F' => DR
  | '7' => DL
  | 'L' => UR
  | _   => UL

def parse (ls : Array String) : Matrix Tile :=
  ls.map (·.trimAsciiEnd.toString.toList.toArray.map parseTile)

def updateGrid (g : Matrix Tile) (x y : Nat) (t : Tile) : Matrix Tile := Id.run do
  let mut g' := g

  if h1 : y < g'.size then
    g' := g'.modify y fun row =>
      if h2 : x < row.size then
        row.set x t
      else
        row

  return g'

def baseCost : Tile → Nat
  | Ob => 0
  | Dm => 0
  | Vr => 2
  | Hr => 3
  | UR => 11
  | UL => 13
  | DR => 5
  | DL => 7

def cost (x y : Nat) (t : Tile) :=
  (1 + y + (x * 1000)) * baseCost t

def validTile (g : Matrix Tile) (x y : Nat) : Tile → Bool
  | Vr => y > 0 && y < g.size - 1 && [Dm,Vr,DR,DL].contains g[y-1]![x]! && [Dm,Vr,UL,UR].contains g[y+1]![x]!
  | Hr => x > 0 && x < g[0]!.size - 1 && [Dm,Hr,DR,UR].contains g[y]![x-1]! && [Dm,Hr,DL,UL].contains g[y]![x+1]!
  | UR => y > 0 && x < g[0]!.size - 1 && [Dm,Vr,DR,DL].contains g[y-1]![x]! && [Dm,Hr,DL,UL].contains g[y]![x+1]!
  | UL => y > 0 && x > 0 && [Dm,Vr,DR,DL].contains g[y-1]![x]! && [Dm,Hr,DR,UR].contains g[y]![x-1]!
  | DR => y < g.size - 1 && x < g[0]!.size - 1 && [Dm,Vr,UL,UR].contains g[y+1]![x]! && [Dm,Hr,DL,UL].contains g[y]![x+1]!
  | DL => y < g.size - 1 && x > 0 && [Dm,Vr,UL,UR].contains g[y+1]![x]! && [Dm,Hr,DR,UR].contains g[y]![x-1]!
  | _  => false

def forcedOk (g : Matrix Tile) (x y : Nat) (t : Tile) : Bool :=
  (!(y > 0           && [Vr,DR,DL].contains g[y-1]![x]!) || [Vr,UR,UL].contains t) &&
  (!(y + 1 < g.size  && [Vr,UR,UL].contains g[y+1]![x]!) || [Vr,DR,DL].contains t) &&
  (!(x > 0           && [Hr,DR,UR].contains g[y]![x-1]!) || [Hr,DL,UL].contains t) &&
  (!(x + 1 < g[y]!.size && [Hr,DL,UL].contains g[y]![x+1]!) || [Hr,DR,UR].contains t)

def ends : Tile → Nat × Nat → List (Nat × Nat)
  | Vr, (x,y) => [(x, y-1), (x, y+1)]
  | Hr, (x,y) => [(x-1, y), (x+1, y)]
  | DR, (x,y) => [(x, y+1), (x+1, y)]
  | DL, (x,y) => [(x, y+1), (x-1, y)]
  | UR, (x,y) => [(x, y-1), (x+1, y)]
  | UL, (x,y) => [(x, y-1), (x-1, y)]
  | _,  _      => []

partial def walk (g : Matrix Tile) (prev cur : Point) : Nat × Nat :=
  match g[cur.2]![cur.1]! with
  | Dm => cur
  | t  => match (ends t cur).filter (· ≠ prev) with
    | [next] => walk g cur next
    | _      => cur

def bad (g : Matrix Tile) (p q r : Point) : Bool :=
  g[p.2]![p.1]! == Dm && walk g r q == p

def noLoopForced (g : Matrix Tile) (x y : Nat) (t : Tile) : Bool :=
  let g' := updateGrid g x y t
  match ends t (x,y) with
  | [p, q] => !(bad g' p q (x,y) || bad g' q p (x,y))
  | _      => true

def fixTile (checkLoops : Bool) (g : Matrix Tile) (x y : Nat) : Option Tile :=
  let valids := [Vr, Hr, UR, UL, DR, DL].filter (fun t => [validTile, forcedOk].all (· g x y t))
  match valids with
  | [v]   => some v
  | [u,v] =>
    if checkLoops then
      if let [w] := [u,v].filter (noLoopForced g x y) then
        some w
      else
        none
    else
      none
  | _     => none

partial def repair (checkLoops : Bool) (g : Matrix Tile) : Matrix Tile :=
  let (m, changed) := Id.run do
    let mut m := g
    let mut changed := false

    for y in [0:g.size] do
      for x in [0:g[y]!.size] do
        if g[y]![x]! == Dm then
          match fixTile checkLoops g x y with
          | .some t =>
            m := updateGrid m x y t
            changed := true
          | .none   => ()
        else ()

     return (m, changed)

  if changed then
    repair checkLoops m
  else
    m

def part1 (g : Matrix Tile) : Nat := Id.run do
  let g' := repair false g
  let mut c := 0

  for y in [0:g'.size] do
    for x in [0:g'[y]!.size] do
      c := c + cost x y g'[y]![x]!

  return c

def part2 (g : Matrix Tile) : Nat := Id.run do
  let g' := repair true g
  let mut c := 0

  for y in [0:g'.size] do
    for x in [0:g'[y]!.size] do
      c := c + cost x y g'[y]![x]!

  return c

def main : IO Unit := do
  let input ← IO.FS.lines "./inputs/day09.txt"
  let contents := parse input

  IO.println s!"Part 1: {part1 contents}"
  IO.println s!"Part 2: {part2 contents}" 
