import Std

def parseIds (input : String) : List Nat :=
  let lines := input.toSlice.lines.toList
  lines.filterMap fun line => line.trimAscii.toNat?

def addId (id : Nat) (counts : List (Nat × Nat)) : List (Nat × Nat) :=
  match counts with
  | [] => [(id, 1)]
  | (key, n) :: rest =>
    if id == key then
      (key, n + 1) :: rest
    else
      (key, n) :: addId id rest

def count (ids : List Nat) : List (Nat × Nat) :=
  match ids with
  | [] => []
  | id :: rest => addId id (count rest)

def main : IO Unit := do
  let input ← IO.FS.readFile "Day1_Input.txt"
  let ids := parseIds input
  let counts := count ids
  let sorted := counts.mergeSort (fun a b => decide (a.2 <= b.2))
  let bottomThree := sorted.take 3
  let answer := bottomThree.foldl (fun product pair => product * pair.1) 1
  IO.println bottomThree
  IO.println answer
