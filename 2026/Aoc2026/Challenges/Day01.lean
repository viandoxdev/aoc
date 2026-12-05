import Aoc2026.Utils
import Std.Data.HashMap

namespace Challenges

abbrev SortedIds := {m: Array Nat // m.size >= 3}

private def parse (input: String): Except String (List Nat) :=
  input.trimAscii.split "\n"
    |>.mapM (String.Slice.toNat)
    |>.toList

private def sortIds (ids: List Nat): Except String SortedIds :=
  let counts := ids.foldl 
    (fun map id => map.insert id (map.getD id 0 + 1))
    ({}: Std.HashMap Nat Nat)
  let sorted := counts.toArray
    |>.qsort (·.snd > ·.snd)
    |>.map (·.fst)
  if h: sorted.size >= 3 then
    .ok ⟨sorted, h⟩
  else
    .error "Input should contain more than 3 different ids"

private def solve (sorted: SortedIds): (Nat × Nat) :=
  let len := sorted.val.size
  let p1 := sorted.val[0] * sorted.val[1] * sorted.val[2]
  let p2 := sorted.val[len - 1] * sorted.val[len - 2] * sorted.val[len - 3]
  (p1, p2)

def Day01 (input: String): Except String (String × String) := do
  let ids ← parse input
  let sorted ← sortIds ids
  let (p1, p2) := solve sorted
  return (toString p1, toString p2)

end Challenges
