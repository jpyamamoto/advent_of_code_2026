import Aoc2026
import Std.Data.HashSet

abbrev Grid := Array (List Nat)
abbrev Point := Nat × Nat
abbrev PointI := Int × Int

instance : HAdd PointI PointI PointI where
  hAdd := fun (x₁,y₁) (x₂,y₂) => (x₁+x₂,y₁+y₂)

instance : HSub PointI PointI PointI where
  hSub := fun (x₁,y₁) (x₂,y₂) => (x₁-x₂,y₁-y₂)

def parseConn (s : String) : Option (Nat × List Nat) :=
  match s.trimAsciiEnd.split '-' |>.toList with
  | n :: ids :: [] => do
    let n' <- n.toNat?
    return (n' , ids.toString.split ',' |>.filterMap (·.toString.toNat?) |>.toList)
  | _ => Option.none


def parseConns : Array String → Array (Nat × List Nat) :=
  Array.filterMap parseConn

def buildGrid (edges : Array (Nat × List Nat)) : Grid := Id.run do 
  let maxIdx := edges.map Prod.fst |>.max?.getD 0
  let mut grid := Array.emptyWithCapacity maxIdx

  for _ in [0:maxIdx+1] do
    grid := grid.push []

  for ⟨ i , nghs ⟩ in edges do
    grid := grid.set! i nghs

  for ⟨ i , nghs ⟩ in edges do
    for j in nghs do
      grid := grid.modify j (fun xs => if xs.contains i then xs else (i :: xs))

  return grid

def parse : Array String → Grid :=
  buildGrid ∘ parseConns

def corners : Grid → List Nat :=
  Array.toList ∘ Array.filterMap (fun (x, i) => if (x.length == 2) then some i else none) ∘ Array.zipIdx

def neighbours : Grid → Nat → List Nat
  | g , i => Array.getD g i []

def flood (g : Grid) : Std.HashMap Nat Nat :=
  Prod.snd $ @bfs Point Nat Nat _ _
    Prod.fst
    Prod.snd
    (fun ⟨n,d⟩ => neighbours g n |>.map (· , d+1))
    (Function.const _ false)
    (corners g |>.map (· , 0))

def findAdjCorners (g : Grid) : Nat × Nat :=
  let ⟨init , cs⟩ := (corners g).splitAt 1

  let c :=
    Prod.fst $
      @bfs Nat Nat Unit _ _
        id
        (Function.const _ ())
        (neighbours g)
        (cs.contains ·)
        init

  (init.head?.getD 0, c.getD 0)

def distsFrom (g : Grid) (m : Nat) : Std.HashMap Nat Nat :=
  Prod.snd $ @bfs (Nat × Nat) Nat Nat _ _
    Prod.fst
    Prod.snd
    (fun ⟨n,d⟩ => neighbours g n |>.map (· , d+1))
    (Function.const _ false)
    [(m , 0)]

def buildCoords (grid : Grid) : Std.HashMap Nat (Nat × Nat) :=
  let ⟨c₁ , c₂⟩ := findAdjCorners grid
  let xs := distsFrom grid c₁
  let ys := distsFrom grid c₂
  let side := xs.getD c₂ 0
  xs.map (fun k v => (v, ys.getD k 0))
  |>.map (fun _ (d₁,d₂) => ((d₁ + d₂ - side) / 2, (d₁ + side - d₂) / 2))

def part1 (g : Grid) : Nat :=
  flood g
  |>.toList
  |>.maxOn? Prod.snd
  |>.map Prod.fst
  |>.getD 0

def part2 (g : Grid) : PointI :=
  let coords := buildCoords g
  let p₁ := (coords.getD 1 (0,0)).map Int.ofNat Int.ofNat
  let p₂ := (coords.getD 2 (0,0)).map Int.ofNat Int.ofNat
  let p₃ := (coords.getD 3 (0,0)).map Int.ofNat Int.ofNat
  let p₄ := (coords.getD 2026 (0,0)).map Int.ofNat Int.ofNat

  let t₁ : PointI := (47, 30)
  let t₂ : PointI := (29, 59)
  let t₃ : PointI := (56, 35)

  let p₂' := p₂ - p₁
  let p₃' := p₃ - p₁

  let t₂' := t₂ - t₁
  let t₃' := t₃ - t₁

  let symmetries : List (PointI → PointI) :=
    [ fun (x, y) => (x, y)
    , fun (x, y) => (x, -y)
    , fun (x, y) => (-x, y)
    , fun (x, y) => (-x, -y)
    , fun (x, y) => (y, x)
    , fun (x, y) => (y, -x)
    , fun (x, y) => (-y, x)
    , fun (x, y) => (-y, -x)
    ]

  let f := symmetries.find? (fun f => f p₂' == t₂' && f p₃' == t₃') |>.getD id
  f (p₄ - p₁) + t₁

def main : IO Unit := do
  let input ← IO.FS.lines "./inputs/day06.txt"
  let contents := parse input

  IO.println s!"Part 1: {part1 contents}" 
  IO.println s!"Part 2: {part2 contents}" 
