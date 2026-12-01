import Std.Data.HashMap


def mostFreq (xs : List Nat) : Nat :=
  have freqMap := xs.foldr (fun (val map) => if map.contains val then map.insert val (map[val]! + 1) else map.insert val 1) ({} : Std.HashMap Nat Nat)
  have mostFreq := freqMap.fold (fun (prev k v) => if v > prev.2 then (k , v) else prev) (0, 0)
  mostFreq.1

def leastFreq (xs : List Nat) : Nat :=
  have freqMap := xs.foldr (fun (val map) => if map.contains val then map.insert val (map[val]! + 1) else map.insert val 1) ({} : Std.HashMap Nat Nat)
  have leastFreq := freqMap.fold (fun (prev k v) => if v < prev.2 then (k , v) else prev) (0, xs.length + 1)
  leastFreq.1

def part1 (input : String) : Nat :=
  have lines := (((input.split "\n").map String.Slice.toNat?).filterMap (·)).toList

  have first := mostFreq lines
  have lines := lines.filter (fun x => x != first)
  have second := mostFreq lines
  have lines := lines.filter (fun x => x != second)
  have third := mostFreq lines

  first * second * third

def part2 (input : String) : Nat :=
  have lines := (((input.split "\n").map String.Slice.toNat?).filterMap (·)).toList

  have first := leastFreq lines
  have lines := lines.filter (fun x => x != first)
  have second := leastFreq lines
  have lines := lines.filter (fun x => x != second)
  have third := leastFreq lines

  first * second * third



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
