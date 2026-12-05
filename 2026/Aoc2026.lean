import LeanHttp
import Aoc2026.Challenges

open LeanHttp

structure Aoc where
  token: String
  session: Session

namespace Aoc

def init (tokenStr: String) : IO Aoc := do
  let ses <- Session.new >>= IO.ofExcept
  return { token := tokenStr, session := ses }

private def inputDir: System.FilePath := "inputs"

private def inputPath (day: Nat) : System.FilePath := inputDir / (toString day)

private def inputRequest (ctx: Aoc) (day: Nat) : Request :=
  Request.get uri!"https://adventofcode.com/2026/day"
    |>.segment (day.repr)
    |>.segment "input"
    |>.header headerName!"Cookie" (Std.Http.Header.Value.ofString! s!"session={ctx.token}")

private def fetchInput (ctx: Aoc) (day: Nat) : IO String := do
  let res ← ctx.session.requestAs (ctx.inputRequest day)
  match res with
  | .ok v _ => return v
  | .status res => throw <| IO.userError s!"Input request for day {day} returned with status {res.status}"
  | .decode mes _ => throw <| IO.userError s!"Input for day {day} could not be decoded {mes}"
  | .transport error => throw <| IO.userError s!"No response for input request for day {day}: {error}"

private def fetchAndSaveInput (ctx: Aoc) (day: Nat) : IO String := do
  let content ← ctx.fetchInput day
  IO.FS.createDirAll inputDir
  IO.FS.writeFile (inputPath day) content
  return content

def getInput (ctx: Aoc) (day: Nat) : IO String := do
  try
    IO.FS.readFile (inputPath day)
  catch
  | .noFileOrDirectory .. => ctx.fetchAndSaveInput day
  | e => throw e

end Aoc
