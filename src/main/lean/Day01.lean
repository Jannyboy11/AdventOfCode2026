import Std.Data.HashMap.Basic
import Parsing

def day01InputFile : System.FilePath := "src/main/resources/day01.in"

def input : IO (List Nat) :=
  Parsing.readNumbers day01InputFile

def occurrences (ids : List Nat) : Std.HashMap Nat Nat :=
  ids.foldl
    (fun counts n => counts.insert n (counts.getD n 0 + 1))
    {}

def sortIds
  (ids : List Nat)
  (occurrences : Std.HashMap Nat Nat)
  (ordering : Nat → Nat → Bool) : List Nat :=
  ids.mergeSort fun a b => ordering (occurrences.getD a 0) (occurrences.getD b 0)

def solve (ids : List Nat) (ordering : Nat → Nat → Bool) : Nat :=
  let counts := occurrences ids
  let sortedIds := (sortIds counts.keys counts ordering)
  (sortedIds.take 3).prod

def main : IO Unit := do
  let ids : List Nat ← input
  let result1 := solve ids (· > ·)
  let result2 := solve ids (· ≤ ·)
  IO.println result1
  IO.println result2
