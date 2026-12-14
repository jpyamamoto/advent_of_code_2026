import Std.Data.HashSet.Basic
import Std.Data.HashMap.Basic
import Std.Data.HashMap.AdditionalOperations
import Batteries.Data.BinaryHeap

open Std (HashSet)
open Std (HashMap)
open Std (Queue)
open Batteries (BinaryHeap)

def countOccurrences {α : Type u} [BEq α] [Hashable α] : List α → Std.HashMap α Nat := 
  Std.HashMap.map (fun _ => List.length) ∘ List.groupByKey id

def allEq {α : Type u} [BEq α] : List α → Bool
  | [] => true
  | (x :: xs) => xs.all (x == ·)

partial def bfs {α : Type u} {β : Type v} {ψ : Type w}
    [BEq β] [Hashable β]
    (getKey : α → β)
    (getVal : α → ψ)
    (next : α → List α)
    (isGoal : α → Bool)
    (init : List α) :
    Option α × HashMap β ψ :=
  let initMap := (∅ : HashMap _ _).insertMany $ init.map (fun v => ⟨getKey v , getVal v⟩)
  let initQueue : Queue α := Queue.empty.enqueueAll init

  let rec loop (visited : HashMap β ψ) (queue : Queue α) : Option α × HashMap β ψ :=
    match queue.dequeue? with
    | .some (n , queue) =>
      if isGoal n then
        ⟨some n , visited⟩
      else
        let toVisit : List α := (next n).filter (fun v => !visited.contains (getKey v))
        let visited' : HashMap β ψ := visited.insertMany $ toVisit.map (fun v => ⟨getKey v , getVal v⟩)
        let queue' : Queue α := queue.enqueueAll toVisit
        loop visited' queue'
    | _ => ⟨ none , visited ⟩

  loop initMap initQueue

partial def dfs {α : Type u} {β : Type v} {ψ : Type w}
    [BEq β] [Hashable β]
    (getKey : α → β)
    (getVal : α → ψ)
    (next : α → List α)
    (isGoal : α → Bool)
    (init : List α) :
    Option α × HashMap β ψ :=
  let rec loop (visited : HashMap β ψ) (stack : List α) : Option α × HashMap β ψ :=
    match stack with
    | n :: stack' =>
      let k := getKey n
      if visited.contains k then
        loop visited stack'
      else
        let visited' : HashMap β ψ := visited.insert k (getVal n)
        if isGoal n then
          ⟨some n, visited'⟩
        else
          loop visited' (next n ++ stack')
    | [] => ⟨ none , visited ⟩

  loop ∅ init

private structure PQEntry (α : Type) where
  fCost : Nat
  depth : Nat
  state : α

private instance {α : Type} : Ord (PQEntry α) where
  compare a b := compare b.fCost a.fCost

partial def aStar {α : Type} [BEq α] [Hashable α]
    (next : α → List α)
    (heuristic : α → Nat)
    (isGoal : α → Bool)
    (init : List α) : Option Nat :=
  let initHeap : BinaryHeap (PQEntry α) :=
    init.foldl (fun h s => h.insert { fCost := heuristic s, depth := 0, state := s }) ∅

  let rec loop (vis : HashSet α) (pq : BinaryHeap (PQEntry α)) : Option Nat :=
    match pq.max with
    | none => none
    | some curr =>
      let pq' := pq.popMax
      if vis.contains curr.state then
        loop vis pq'
      else if isGoal curr.state then
        some curr.depth
      else
        let vis' := vis.insert curr.state
        let nextDepth := curr.depth + 1
        let pq'' := (next curr.state).foldl (fun h nxt =>
          if vis'.contains nxt then
            h
          else
            h.insert { fCost := nextDepth + heuristic nxt, depth := nextDepth, state := nxt }
        ) pq'
        loop vis' pq''

  loop ∅ initHeap

def splitString {ρ : Type} {σ : String.Slice → Type} 
  [(s : String.Slice) → Std.Iterator (σ s) Id (String.Slice.Pattern.SearchStep s)]
    (s : String) (p : ρ) [inst : String.Slice.Pattern.ToForwardSearcher p σ] : List String :=
  (s.split p).toList.map (·.toString)
