def Option.toExceptWith (opt: Option α) (err: Unit → β): Except β α :=
  match opt with
  | some v => .ok v
  | none => .error $ err ()

def String.Slice.toNat (s: String.Slice): Except String Nat :=
  s.toNat?.toExceptWith (fun () => s!"Invalid Nat: '{s}'")
