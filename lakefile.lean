import Lake

open Lake DSL

package AdventOfCode2026 where
  srcDir := "src/main/lean"

lean_lib Parsing

lean_exe Day01 where
  root := `Day01
