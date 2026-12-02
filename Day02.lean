abbrev Color := Fin 6
abbrev Color.Red : Color := 0
abbrev Color.Orange : Color := 1
abbrev Color.Yellow : Color := 2
abbrev Color.Green : Color := 3
abbrev Color.Blue : Color:= 4
abbrev Color.Violet : Color := 5

def Color.fromChar (char : Char) : Option Color :=
  match char with
    | 'r' => some .Red
    | 'o' => some .Orange
    | 'y' => some .Yellow
    | 'g' => some .Green
    | 'b' => some .Blue
    | 'v' => some .Violet
    | _ => none


def distanceTo (src dst : Color) : Nat :=
  ((dst - 1) - src).val + 1

def part1 (input : String) : Nat := 
  let parsed := input.toList.filterMap Color.fromChar

  let (_, dist) := parsed.foldl (fun (cur_color, cur_dist) to => (to, cur_dist + distanceTo cur_color to)) (Color.Red, 0)
  dist


def pickNext (color : Color) (freq : Vector Nat 6) : Option Color :=
  let ordering := (List.finRange 6).mergeSort (fun a b => distanceTo color a > distanceTo color b)

  ordering.find? (fun c => freq[c] > 0)


def part2 (input : String) : Nat := 
  let parsed := input.toList.filterMap Color.fromChar

  let init_freq := parsed.foldl (fun mp color => mp.modify color (· + 1)) (Vector.replicate 6 0)
  let n := parsed.length
  let init := (Color.Red, 0, init_freq)

  let (_, dist, _) := Nat.fold n (init := init) (fun _ _ (color, dist, freq) =>
    let next := (pickNext color freq).get!
    let dist := dist + distanceTo color next
    let freq := freq.modify next (· - 1)
    (next, dist, freq))

  dist

def main : IO Unit := do
  let input ← (← IO.getStdin).readToEnd
  IO.println s!"Part 1: {part1 input}"
  IO.println s!"Part 2: {part2 input}"


#eval part1 "roygbv"
#eval part1 "vbgyor"
#eval part1 "vvvvvv"

#eval part2 "roygbvroygbvroygbv"

