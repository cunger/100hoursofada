--------------------------------------
-- https://adventofcode.com/2026/day/5
--------------------------------------
package Aoc2026_05 is

   function Solve_Part1 return Natural;
   function Solve_Part2 return Natural;

private

   -- All buttons that my fancy microwave has.
   type Button is (
      Append_4,
      Append_7,
      Bksp,
      Divide_By_2,
      Multiply_By_6,
      Multiply_By_9,
      Oct,
      Replace_0_By_9,
      Replace_1_By_9
   );

   function Press_Button (B : Button; Input : String) return String;

end Aoc2026_05;