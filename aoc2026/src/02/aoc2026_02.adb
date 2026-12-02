with Ada.Text_IO;

package body Aoc2026_02 with SPARK_Mode => On is

   function Solve_Part1 return Natural is
      Cursor : Waypoint := 1;
      Traveled_Distance : Natural := 0;
   begin
      for I in P'Range loop
         Traveled_Distance := @ + To_Mod_6 (P (I) - Cursor);
         Cursor := P (I);
      end loop;

      return Traveled_Distance;
   end Solve_Part1;

   function Solve_Part2 return Natural is
   begin
      return 0;
   end Solve_Part2;

   function To_Mod_6 (N : Integer) return Waypoint is
   begin
      return ((N - 1) mod 6) + 1;
   end To_Mod_6;

end Aoc2026_02;