import Std.Data.HashMap.Basic

inductive Color where 
| Red
| Orange
| Yellow
| Green
| Blue
| Violet
deriving BEq, Hashable

def Color.fromChar (char : Char) : Color :=
  match char with
    | 'r' => Color.Red
    | 'o' => Color.Orange
    | 'y' => Color.Yellow
    | 'g' => Color.Green
    | 'b' => Color.Blue
    | 'v' => Color.Violet
    | _ => Color.Red

def Color.ord (color : Color) : Fin 6  :=
  match color with
  | Color.Red => 0
  | Color.Orange => 1
  | Color.Yellow => 2
  | Color.Green => 3
  | Color.Blue => 4
  | Color.Violet => 5

def Color.prev (color : Color) : Color := 
  match color with
  | Color.Red => Color.Violet
  | Color.Orange => Color.Red
  | Color.Yellow => Color.Orange
  | Color.Green => Color.Yellow
  | Color.Blue => Color.Green
  | Color.Violet => Color.Blue


def distanceTo (from_ to : Color) : Nat :=
  let from_ := Color.ord from_
  let to := Color.ord to

  if to <= from_ then to + 6 - from_ else to - from_

def part1 (input : String) : Nat := 
  let input := input.toList.filter Char.isAlphanum
  let parsed := input.map Color.fromChar

  let (_final_color, dist) := parsed.foldl (fun (cur_color, cur_dist) to => (to, cur_dist + distanceTo cur_color to)) (Color.Red, 0)
  dist

def part2_rec (fuel: Nat) (cur_color: Color) (maybe_next_color : Color) (dist : Nat) (freq : Vector Nat 6) : Nat :=
  match fuel with
  | 0 => dist
  | n + 1 => 
  if freq.all (fun x => x == 0) then
    dist
  else
    if freq.get maybe_next_color.ord > 0 then
      let freq := freq.set! maybe_next_color.ord (freq.get maybe_next_color.ord - 1)
      part2_rec n maybe_next_color maybe_next_color (dist + distanceTo cur_color maybe_next_color) freq
    else
      part2_rec n cur_color maybe_next_color.prev dist freq



def part2 (input : String) : Nat := 
  let input := input.toList.filter Char.isAlphanum
  let parsed := input.map Color.fromChar

  let freq := parsed.foldl (fun mp color => mp.set! (Color.ord color) (mp.get (Color.ord color) + 1)) (Vector.replicate 6 0)
  let fuel := 6 * freq.foldl (fun sum x => sum + x) 0
  part2_rec fuel Color.Red Color.Red 0 freq

def main : IO Unit := do
  let input ← (← IO.getStdin).readToEnd
  IO.println s!"Part 1: {part1 input}"
  IO.println s!"Part 2: {part2 input}"

#eval part1 "roygbv"
#eval part1 "vbgyor"
#eval part1 "vvvvvv"

#eval part2 "roygbvroygbvroygbv"
