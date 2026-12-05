import Std.Data.HashSet

inductive Color where
  | Red
  | Orange
  | Yellow
  | Green
  | Blue
  | Violet
  | Unknown
  deriving DecidableEq, Repr, Hashable

def Color.from_char (c : Char) : Option Color :=
  match c with
  | 'r' => some .Red
  | 'o' => some .Orange
  | 'y' => some .Yellow
  | 'g' => some .Green
  | 'b' => some .Blue
  | 'v' => some .Violet
  | '?' => some .Unknown
  | _ => none

def parse_line (line : String) : List Color :=
  line.toList.filterMap Color.from_char


def sat (target : List Color) (size : Nat) : Bool :=
  Nat.fold size (init := true) (fun offset _ state =>
    let x := Nat.fold (target.length / size + 1) (init := ({} : Std.HashSet Color)) (fun base _ set => 
      let idx := base * size + offset
      match target[idx]? with
      | some c => set.insert c
      | none => set
    )
    state && (x.size <= 1 || x.size == 2 && .Unknown ∈ x)
  )


def attempt (target : List Color) : Option Nat :=
  let choices := List.range' 1 (target.length)
  let f := sat target
  choices.find? f
    

def part1 (input : String) : Nat :=
  let lines := (input.split '\n').filter (!String.Slice.isEmpty ·)

  lines.fold (fun res line =>
    res + (attempt (parse_line line.toString)).get!
    ) 0

def part2 (input : String) : Nat :=
  (attempt (parse_line input)).get!


def main : IO Unit := do
  let input ← (← IO.getStdin).readToEnd
  IO.println s!"Part 1: {part1 input}"
  IO.println s!"Part 2: {part2 input}"

