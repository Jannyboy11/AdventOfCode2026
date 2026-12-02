def parseNumbers (content : String) : Except String (List Nat) := do
  let lines := content.lines.toList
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

def readSingleLineAs {α : Type} (fileName : System.FilePath) (f : Char → Except String α) : IO (Array α) := do
  let lines ← IO.FS.lines fileName
  let line := lines[0]!
  match line.toList.mapM f with
  | .ok xs => return xs.toArray
  | .error e => throw (IO.userError e)

end Parsing
