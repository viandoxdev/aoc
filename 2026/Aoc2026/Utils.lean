import Std.Data.Iterators

def Option.toExceptWith (opt: Option α) (err: Unit → β): Except β α :=
  match opt with
  | some v => .ok v
  | none => .error $ err ()

def String.Slice.toNat (s: String.Slice): Except String Nat :=
  s.toNat?.toExceptWith (fun () => s!"Invalid Nat: '{s}'")

def Std.Iter.enumerate [Iterator α Id β] (it: Std.Iter (α := α) β) :=
  it.zip (0...*).iter

def Std.Iter.slidingPairs [Iterator α Id β] (it: Std.Iter (α := α) β) :=
  it.zip (it.drop 1)

def Array.unorderedPairs {α: Type} (a: Array α) :=
  a.iter.enumerate
    |>.flatMap fun (x, i) =>
      Std.Iter.repeat id x |>.zip (a.iterFromIdx (i + 1))

def Array.upperBound (as: Array α) (k: α) (lt: α → α → Bool): Nat :=
  go 0 as.size (Nat.le_refl _)
where
  go (lo hi : Nat) (h : hi ≤ as.size) : Nat :=
    if hlt : lo < hi then
      let mid := lo + (hi - lo) / 2
      have hmid : mid < as.size := by omega
      if lt k as[mid] then
        go lo mid (by omega)
      else
        go (mid + 1) hi h
    else
      lo
  termination_by hi - lo
