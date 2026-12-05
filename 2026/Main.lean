import Aoc2026

abbrev ChallengeResult := Except String (String × String)
abbrev ChallengeFn := String -> ChallengeResult

def placeholder1 (_input: String): ChallengeResult := .ok ("123", "456")
def placeholder2 (_input: String): ChallengeResult := .error "She shot me"

def formatDuration (nanos: Nat): String :=
  if nanos < 1_000 then s!"{nanos} ns"
  else if nanos < 1_000_000 then s!"{nanos / 1_000} µs"
  else if nanos < 1_000_000_000 then s!"{nanos / 1_000_000} ms"
  else s!"{nanos / 1_000_000_000} s"

def dayCount := 12
-- Target runtime for each day, in nanos
def targetSum := 1_000_000_000
def target := targetSum / dayCount

def formatColoredDuration (nanos: Nat) (target: Nat): String :=
  if nanos < 8 * target / 10 then s!"\x1b[92m{formatDuration nanos}\x1b[0m"
  else if nanos <= target then s!"\x1b[93m{formatDuration nanos}\x1b[0m"
  else s!"\x1b[91m{formatDuration nanos}\x1b[0m"

structure ChallengeRun where
  day: Nat
  result: ChallengeResult
  duration: Nat

def runDay (ctx: Aoc) (day: Nat) (fn: ChallengeFn): IO ChallengeRun := do
  let input ← ctx.getInput day
  let t_start ← IO.monoNanosNow
  let result := fn input
  let t_end ← IO.monoNanosNow 
  return { day, result, duration := t_end - t_start }

def displayRun (run: ChallengeRun) := 
  match run.result with
  | .ok (part1, part2) => do
    IO.println s!"[Day {run.day}]"
    IO.println s!"  Part1: {part1}"
    if part2 != "" then 
      IO.println s!"  Part2: {part2}"
  | .error e => do
    IO.println s!"\x1b[91m[Day {run.day}]"
    IO.println s!"  Failed with error: {e}\x1b[0m"

def displayResults (runs: List ChallengeRun) (total_runtime: Nat): IO Unit := do
  let sum_runtime := runs.map (·.duration) |>.sum 
  IO.println "AOC 2026:\n"
  runs.forM displayRun
  IO.println "\nTimings\n"
  for run in runs do
    IO.println s!"  Day {run.day}: {formatColoredDuration run.duration target}"
  IO.println s!"\nSum: {formatColoredDuration sum_runtime targetSum} (sum of individual runtimes)"
  IO.println s!"Total: {formatDuration total_runtime} (total runtime, IO included)"
  IO.println s!"\nDone"

def getToken: IO String :=
  (IO.FS.readFile "../session") <&> (·.trimAscii.copy)

def main : IO Unit := do
  let t_start ← IO.monoNanosNow
  let token ← getToken
  let ctx ← (Aoc.init token).run >>= IO.ofExcept 
  let runs ← challenges.mapM (λ (day, run) => runDay ctx day run)
  let t_end ← IO.monoNanosNow 
  displayResults runs (t_end - t_start)
