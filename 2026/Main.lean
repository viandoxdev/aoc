import Aoc2026

abbrev ChallengeResult := Except String (String × String)
abbrev ChallengeFn := String → ChallengeResult

def padZero (n width: Nat): String :=
  let s := toString n
  String.ofList (List.replicate (width - s.length) '0') ++ s

-- Format a number with decimals, to format x...x.y...y with n ys
-- call `formatDecimal x...xy...y n`
def formatDecimal (n places: Nat) :=
  let div := 10 ^ places
  s!"{n / div}.{padZero (n % div) places}"

def formatDuration (nanos: Nat): String :=
  if nanos < 500 then s!"{nanos} ns"
  else if nanos < 500_000 then s!"{formatDecimal (nanos / 100) 1} µs"
  else if nanos < 500_000_000 then s!"{formatDecimal (nanos / 100_000) 1} ms"
  else s!"{formatDecimal (nanos / 100_000_000) 1} s"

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
  let tStart ← IO.monoNanosNow
  let result := fn input
  let tEnd ← IO.monoNanosNow 
  return { day, result, duration := tEnd - tStart }

def displayRun (run: ChallengeRun): IO Unit := do
  match run.result with
  | .ok (part1, part2) =>
    IO.println s!"[Day {run.day}]"
    IO.println s!"  Part1: {part1}"
    unless part2.isEmpty do 
      IO.println s!"  Part2: {part2}"
  | .error e =>
    IO.println s!"\x1b[91m[Day {run.day}]"
    IO.println s!"  Failed with error: {e}\x1b[0m"

def displayResults (runs: List ChallengeRun) (totalRuntime: Nat): IO Unit := do
  let sumRuntime := runs.map (·.duration) |>.sum 
  IO.println "AOC 2026:\n"
  runs.forM displayRun
  IO.println "\nTimings\n"
  for run in runs do
    IO.println s!"  Day {run.day}: {formatColoredDuration run.duration target}"
  IO.println s!"\nSum: {formatColoredDuration sumRuntime targetSum} (sum of individual runtimes)"
  IO.println s!"Total: {formatDuration totalRuntime} (total runtime, IO included)"
  IO.println s!"\nDone"

def getToken: IO String :=
  (IO.FS.readFile "../session") <&> (·.trimAscii.copy)

def main : IO Unit := do
  let tStart ← IO.monoNanosNow
  let token ← getToken
  let ctx ← Aoc.init token
  let runs ← challenges.mapM (fun (day, run) => runDay ctx day run)
  let tEnd ← IO.monoNanosNow 
  displayResults runs (tEnd - tStart)
