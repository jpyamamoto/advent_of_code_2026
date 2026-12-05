import Std.Data.HashMap.Basic
import Std.Data.HashMap.AdditionalOperations

def countOccurrences {α : Type u} [BEq α] [Hashable α] : List α → Std.HashMap α Nat := 
  Std.HashMap.map (fun _ => List.length) ∘ List.groupByKey id

def allEq {α : Type u} [BEq α] : List α → Bool
  | [] => true
  | (x :: xs) => xs.all (x == ·)
