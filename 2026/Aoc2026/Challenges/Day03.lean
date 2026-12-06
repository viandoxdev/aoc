import Std.Data.Iterators
import Aoc2026.Utils

namespace Challenges

private def parseLine (line: String.Slice): Except String (Array Nat) :=
  line.chars
    |>.enumerate 
    |>.filterMapM (fun
      | ('#', i) => .ok (some i)
      | ('.', _) => .ok none
      | (c, _) => .error s!"Expected '#' or '.' got '{c}'"
    )
    |>.toArray 

private def parse (input: String): Except String $ Array (Array Nat) :=
  input.trimAscii.split "\n"
    |>.mapM parseLine
    |>.toArray

private def lineHas (line: Array Nat) (val: Nat): Bool := line.binSearchContains val (· < ·)

private def lineHasPair (pair: Nat × Nat) (line: Array Nat) : Bool :=
  lineHas line pair.fst && lineHas line pair.snd

private def gridHas (grid: Array $ Array Nat) (x y: Nat) : Bool :=
  if h: y < grid.size then
    lineHas (grid[y]'h) x
  else false

private def part1 (grid: Array (Array Nat)): Nat :=
  grid.mapIdx (fun y line => 
    line.unorderedPairs
      |>.filter (fun (s, e) => 
        let ey := y + e - s
        grid[ey]?.map (lineHasPair (s, e))
          |>.getD false
      )
      |>.length
  )
  |>.sum

private def secondCornersIter (grid: Array $ Array Nat) (x y: Nat) :=
  grid.iterFromIdx y
    |>.zip (y...*).iter
    |>.flatMap fun (line, ly) =>
      let i := line.upperBound x (· < ·)
      line.iterFromIdx i |>.zip (Std.Iter.repeat id ly)

private def part2 (grid: Array (Array Nat)): Nat :=
  grid.mapIdx (fun y line =>
    line.map (fun x => 
      secondCornersIter grid x y 
        |>.filter (fun (nx, ny) =>
          let dx := nx - x
          let dy := ny - y
          x >= dy && gridHas grid (x + dx - dy) (y + dx + dy) && gridHas grid (x - dy) (y + dx))
        |>.length)
      |>.sum)
    |>.sum

def Day03 (input: String): Except String (String × String) := do
  let grid ← parse input
  let p1 := part1 grid
  let p2 := part2 grid
  .ok (toString p1, toString p2)

end Challenges
