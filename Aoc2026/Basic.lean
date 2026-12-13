import Std.Data.HashMap.Basic
import Std.Data.HashMap.AdditionalOperations
open Std (HashMap)
open Std (Queue)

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

def splitString {ρ : Type} {σ : String.Slice → Type} 
  [(s : String.Slice) → Std.Iterator (σ s) Id (String.Slice.Pattern.SearchStep s)]
    (s : String) (p : ρ) [inst : String.Slice.Pattern.ToForwardSearcher p σ] : List String :=
  (s.split p).toList.map (·.toString)
