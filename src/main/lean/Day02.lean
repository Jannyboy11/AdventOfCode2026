import Parsing

def day02InputFile : System.FilePath := "src/main/resources/day02.in"

inductive Colour where
  | red
  | orange
  | yellow
  | green
  | blue
  | violet
  deriving Repr, BEq

def toColour (char : Char) : Except String Colour :=
  match char with
  | 'r' => .ok .red
  | 'o' => .ok .orange
  | 'y' => .ok .yellow
  | 'g' => .ok .green
  | 'b' => .ok .blue
  | 'v' => .ok .violet
  | _ => .error s!"Invalid colour: {char}"

def input : IO (Array Colour) :=
  Parsing.readSingleLineAs day02InputFile toColour

structure RobotState where
  position : Nat
  colour : Colour
  deriving Repr, BEq

def colourFromOrdinal (ordinal : Fin 6) : Colour :=
  match ordinal with
  | 0 => .red
  | 1 => .orange
  | 2 => .yellow
  | 3 => .green
  | 4 => .blue
  | 5 => .violet

def colourToOrdinal (colour : Colour) : Fin 6 :=
  match colour with
  | .red => 0
  | .orange => 1
  | .yellow => 2
  | .green => 3
  | .blue => 4
  | .violet => 5

theorem colour_from_ordinal_inverse_to_ordinal (colour: Colour) : colour = colourFromOrdinal (colourToOrdinal colour) := by
  cases colour <;> rfl

def toFin6 (n : Nat) : Fin 6 :=
  ⟨n % 6, Nat.mod_lt _ (by omega)⟩

def finMod (x y : Fin 6) : Fin 6 :=
  toFin6 ((x.val + y.val) % 6)

def step (state : RobotState) (instruction : Colour) : RobotState :=
  let step := match finMod (colourToOrdinal instruction - colourToOrdinal state.colour + 6) 6 with
    | 0 => 6
    | other => other
  let newPos := state.position + step
  let newColour := colourFromOrdinal (toFin6 (newPos % 6))
  { position := newPos, colour := newColour }

def solve1 (program : Array Colour) : Nat :=
  let initState : RobotState := { position := 0, colour := .red }
  let endState := program.foldl step initState
  endState.position

def colourRank (colour : Colour) : Nat :=
  (6 - (colourToOrdinal colour).val) % 6

def colourLessThanEqual (colour1 : Colour) (colour2 : Colour) : Bool :=
  colourRank colour1 ≤ colourRank colour2

def solve2 (program : Array Colour) : Nat :=
  let coloursList := program.toList
  let sortedList := coloursList.mergeSort colourLessThanEqual
  solve1 sortedList.toArray

def main : IO Unit := do
  let program ← input
  IO.println $ solve1 program
  IO.println $ solve2 program
