def part1 (input : String) : Nat :=
  0

def part2 (input : String) : Nat :=
  0

def main : IO Unit := do
  let input ← (← IO.getStdin).readToEnd
  IO.println s!"Part 1: {part1 input}"
  IO.println s!"Part 2: {part2 input}"
