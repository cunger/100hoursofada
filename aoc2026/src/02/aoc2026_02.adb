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
      return 6 * Count (1, P) +
         6 * Count (6, P) - 1 +
         6 * Count (5, P) - 1 +
         6 * Count (4, P) - 1 +
         6 * Count (3, P) - 1 +
         6 * Count (2, P) - 1;
      -- Since we start on 1, we should first counts 1s, each with a distance of 6.
      -- Then the order should be 6, 5, 4, 3, 2. The first occurrence of each of them
      -- travels a distance of 5, the rest a distance of 6.
   end Solve_Part2;

   function To_Mod_6 (N : Integer) return Waypoint is
   begin
      return ((N - 1) mod 6) + 1;
   end To_Mod_6;

   function Count (W : Waypoint; P : Program) return Natural is
      C : Natural := 0;
   begin
      for I in P'Range loop
         if P (I) = W then
            C := @ + 1;
         end if;
      end loop;

      return C;
   end Count;

end Aoc2026_02;