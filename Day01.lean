import Std.Data.HashMap


def top3 (xs : List Nat) (comp : Nat -> Nat -> Bool) : Nat × Nat × Nat :=
  have freqMap := xs.foldl (fun (map val) => map.insert val (map.getD val 0 + 1)) ({} : Std.HashMap Nat Nat)
  have sorted := freqMap.toList.mergeSort (fun a b => comp a.2 b.2)

  (sorted[0]!.1, sorted[1]!.1, sorted[2]!.1)

def part1 (input : String) : Nat :=
  have lines := (((input.split "\n").map String.Slice.toNat?).filterMap (·)).toList

  have (a, b, c) := top3 lines ( · >= · )
  a * b * c

def part2 (input : String) : Nat :=
  have lines := (((input.split "\n").map String.Slice.toNat?).filterMap (·)).toList

  have (a, b, c) := top3 lines ( · <= · )
  a * b * c

def main : IO Unit := do
  let input ← (← IO.getStdin).readToEnd
  IO.println s!"Part 1: {part1 input}"
  IO.println s!"Part 2: {part2 input}"

def testInp := 
"57
57
55
57
76
78
57
45
43
78
43
76
43
78
57
45
57
76
43
43
76"

#eval part1 testInp
#eval part2 testInp
