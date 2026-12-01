def parseNumbers (content : String) : Except String (List Nat) := do
  let lines := (content.splitOn "\n").filter (not ·.isEmpty)
  lines.mapM fun line => do
    match line.toNat? with
    | some n => pure n
    | none => throw s!"Invalid natural number: {line}"

namespace Parsing

def readNumbers (fileName : System.FilePath) : IO (List Nat) := do
  let content ← IO.FS.readFile fileName
  match parseNumbers content with
  | .ok numbers => pure numbers
  | .error msg => throw (IO.userError msg)

end Parsing
