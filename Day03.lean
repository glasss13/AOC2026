import Std.Data.HashSet

def isTree (c : Char) : Bool := c == '#'

def numSquaresFrom (row col : Nat) (grid : List (List Char)) : Nat :=
  let distance := min (grid.length - row - 1) (grid[0]!.length - col - 1)

  Nat.fold distance (init := 0) (fun i _ state =>
    let tl := (row, col)
    let tr := (row, col + i + 1)
    let bl := (row + i + 1, col)
    let br := (row + i + 1, col + i + 1)

    let c_tl := grid[tl.1]![tl.2]!
    let c_tr := grid[tr.1]![tr.2]!
    let c_bl := grid[bl.1]![bl.2]!
    let c_br := grid[br.1]![br.2]!

    if isTree c_tl && isTree c_tr && isTree c_bl && isTree c_br then
      state + 1
    else
      state
    )

def part1 (input : String) : Nat :=
  let lines := (input.split "\n").toList.filter (!String.Slice.isEmpty ·)
  let grid := lines.map (fun line => line.chars.toList)

  Nat.fold grid.length (init := 0) (fun row _ state =>
    let count := Nat.fold grid[row].length (init := 0) (fun col _ row_state =>
      row_state + numSquaresFrom row col grid)


    state + count)

def part2 (input : String) : Nat :=
  let cols := (input.toList.findIdx? (· == '\n')).get!

  let (_, trees) := (input.toList.filter (!Char.isWhitespace ·)).foldl (fun (idx, trees) c =>
    let row := idx / cols
    let col := idx % cols
    if isTree c then
      (idx + 1, trees.insert (row, col))
    else
      (idx + 1, trees)
    ) (0, ({} : Std.HashSet (Int × Int)))


  trees.fold (init := 0) (fun state1 (row1, col1) =>
    state1 + trees.fold (init := 0) (fun state2 (row2, col2) =>
      if !(row1 <= row2 && col1 < col2) then
        state2
      else
        let row_diff := row2 - row1
        let col_diff := col2 - col1
        
        let row3 := row2 + col_diff
        let col3 := col2 - row_diff
        let row4 := row3 - row_diff
        let col4 := col3 - col_diff

        if trees.contains (row3, col3) && trees.contains (row4, col4) then
          state2 + 1
        else state2
    )
  )

def main : IO Unit := do
  let input ← (← IO.getStdin).readToEnd
  IO.println s!"Part 1: {part1 input}"
  IO.println s!"Part 2: {part2 input}"


#guard part1 "#.#.#
.....
#.#.#
.....
#.#.#" == 5

#guard part1 "#####
#####
#####
#####
#####" == 30

#eval part1 "#..#
.##.
.##.
#..#"

#eval part2 "#...#
.....
.....
.....
#...#"

#eval part2 ".#...
....#
.....
#....
...#."


#eval part2 "#######
#######
#######
#######
#######
#######
#######"

#guard part2 "#######
#######
#######
#######
#######
#######
#######" == 196
