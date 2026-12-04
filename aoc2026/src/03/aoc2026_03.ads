--------------------------------------
-- https://adventofcode.com/2026/day/3
--------------------------------------

package Aoc2026_03 with SPARK_Mode => On is

   function Solve_Part1 return Natural;
   function Solve_Part2 return Natural;

private

   subtype Index is Integer range 1 .. 141;
   type Forest is array (Index, Index) of Boolean;

   F : Forest := [others => [others => False]];

   procedure Read_Input;

   function Restrict_To_Index_Range (N : Natural) return Index;

end Aoc2026_03;