import Aoc2026
import Std.Data.HashMap

open Std (HashMap)

abbrev Matrix α := Array (Array α)

inductive Dir where
  | North : Dir
  | South : Dir
  | East : Dir
  | West : Dir
  deriving Repr, BEq, Inhabited, Hashable

open Dir

inductive Tile where
  | Wall : Tile
  | Path : Tile
  deriving Repr, BEq, Inhabited

open Tile

def parse : String → HashMap Char (Matrix Char × Matrix Tile) :=
  HashMap.ofList ∘ List.filterMap parseRoom ∘ List.map (splitString (p := "\n\n")) ∘ splitString (p := "Room ")
  where
    parseRoom : List String → Option (Char × Matrix Char × Matrix Tile)
    | roomId :: recMode :: munMode :: _ => some (parseRoomId roomId, parseRecMode recMode, parseMunMode munMode)
    | _ => none

    parseRoomId (s : String) : Char := (s.find Char.isAlphanum).get!
    parseRecMode (s : String) : Matrix Char :=
      s.lines.map (fun l => l.chars.toArray) |>.toArray
    parseMunMode (s : String) : Matrix Tile :=
      s.lines.map (fun l => l.chars.filterMap parseMunChar |>.toArray) |>.toArray
    parseMunChar : Char → Option Tile
    | '#' => some Wall
    | '.' => some Path
    |  _  => none

def neighbours (g : Matrix Tile) : Point → List Point
  | (x,y) => [(x-1,y),(x+1,y),(x,y-1),(x,y+1)].filter fun (x,y) =>
      y < g.size && x < g[y]!.size && g[y]![x]! == Path

def doorways (g : Matrix Tile) : Vector (Dir × Point) 4 :=
  let northDoor := (g[0]!.findIdx (· == Path), 0)
  let southDoor := (g[g.size-1]!.findIdx (· == Path), g.size-1)
  let westDoor  := (0, (0...g.size).iter.find? (g[·]![0]! == Path) |>.getD 0)
  let eastDoor  := (g[0]!.size-1, (0...g.size).iter.find? (g[·]![g[0]!.size-1]! == Path) |>.getD 0)
  #v[(North, northDoor), (South, southDoor), (West, westDoor), (East, eastDoor)]

def flood (g : Matrix Tile) (init : List Point) : HashMap Point Nat :=
  Prod.snd $ @bfs (Point × Nat) Point Nat _ _
    Prod.fst
    Prod.snd
    (fun (n,d) => neighbours g n |>.map (·,d+1))
    (Function.const _ false)
    (init.map (·,0))

def distsDoors (g : Matrix Tile) : HashMap (Dir × Dir) (Option Nat) :=
  let doors := doorways g
  let dists := doors.map (Prod.map id (flood g [·]))
  HashMap.ofList ∘ List.filter (fun ((s,t),_) => s != t) ∘ Vector.toList
    $ dists.flatMap fun (d₁,ds) => doors.map fun (d₂,p₂) => ((d₁,d₂), ds.get? p₂)

def opposite : Dir → Dir
  | North => South
  | South => North
  | West => East
  | East => West

def move (n : Nat) : Dir → Point → Option Point
  | North , (x,y) => some (x,y-1)
  | South , (x,y) => if y+1 < n then some (x,y+1) else none
  | West  , (x,y) => some (x-1,y)
  | East  , (x,y) => if x+1 < n then some (x+1,y) else none

def middle (n : Nat) (d : Dir) : Point :=
  let m := n / 2
  match d with
  | North => (m,0)
  | South => (m,n-1)
  | West  => (0,m)
  | East  => (n-1,m)

def crossDist (prev : HashMap Char (HashMap (Dir × Dir) (Option Nat)))
    (gridMun : Matrix Char) (s t : Dir) : Option Nat :=
  Option.map Prod.snd ∘ Prod.fst $ 
    @bfs ((Point × Dir) × Nat) (Point × Dir) Nat _ _
      Prod.fst
      Prod.snd
      (fun (((x,y),p),d) =>
        let withinGrid :=
          [North, South, West, East]
          |>.filter (· != p)
          |>.filterMap (fun p' => prev[gridMun[y]![x]!]![(p,p')]!.map (((x,y),p'),d+·))
        let outsideGrid :=
          match move gridMun.size p (x,y) with
          | some q => [((q, opposite p), d+1)]
          | none   => []

        outsideGrid ++ withinGrid)
      (fun (p,_) => p == (middle gridMun.size t, t))
      [((middle gridMun.size s, s), 0)]

def levelUp (rooms : HashMap Char (Matrix Char × Matrix Tile))
    (prev : HashMap Char (HashMap (Dir × Dir) (Option Nat)))
    : HashMap Char (HashMap (Dir × Dir) (Option Nat)) :=
  rooms.map fun _ (gridRec,_) =>
    let dirs := [North, South, East, West]
    let pairs := dirs.flatMap fun s => dirs.filterMap fun t =>
      if s == t then none else some ((s, t), crossDist prev gridRec s t)

    HashMap.ofList pairs

def part1 (rooms : HashMap Char (Matrix Char × Matrix Tile)) : Nat :=
  let distsMun := rooms.map fun _ => distsDoors ∘ Prod.snd

let rec loop : Nat → HashMap Char (HashMap (Dir × Dir) (Option Nat))
  | 0     => distsMun
  | n + 1 => levelUp rooms (loop n)

  (loop 9)['T']![(West, East)]!.getD 0

def main : IO Unit := do
  let input ← IO.FS.readFile "./inputs/day12.txt"
  let contents := parse input

  IO.println s!"Part 1: {part1 contents}"
