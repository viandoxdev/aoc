namespace Challenges

private abbrev Color := Fin 6

private def parse (input: String): Except String (List Color) :=
  input.trimAscii.bytes
    |>.map Char.ofUInt8 
    |>.mapM (fun
      | 'r' => .ok 0
      | 'o' => .ok 1
      | 'y' => .ok 2
      | 'g' => .ok 3
      | 'b' => .ok 4
      | 'v' => .ok 5
      | c => .error s!"Expected one of 'roybgv', got '{c}'")
    |>.toList

private def part1 (program: List Color): Nat :=
  program.foldl (fun (p, sum) c => 
    if c > p then (c, sum + c - p)
    else (c, sum + 6 + c - p)
  ) (0, 0)
    |>.snd

private def part2 (program: List Color): Nat :=
  let counts := program.foldl (fun a c => a.set c (a[c] + 1)) (Vector.replicate 6 0)
  let reds := counts[0]
  let others := counts.toArray.toSubarray 1
  let othersTotal := others.foldr (fun o (s, c, p) => 
    if o >= 1 then 
      if c > p then (s + (o - 1) * 6 + c - p, c - 1, c)
      else (s + o * 6 + c - p, c - 1, c)
    else
      (s, c - 1, p))
    (0, 5, 0)
    |>.fst
  othersTotal + reds * 6

def Day02 (input: String): Except String (String × String) := do
  let program ← parse input
  let p1 := part1 program
  let p2 := part2 program
  .ok (toString p1, toString p2)

end Challenges
