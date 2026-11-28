with Ada.Text_IO;
with Aoc2026_01;

procedure Aoc2026 is
   procedure Print (Line : String) renames Ada.Text_IO.Put_Line;
begin
   Print ("--- 01 ---");
   Print (Aoc2026_01.Solve_Part1'Image);
   Print (Aoc2026_01.Solve_Part2'Image);
end Aoc2026;
