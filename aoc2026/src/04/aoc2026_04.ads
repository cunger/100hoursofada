--------------------------------------
-- https://adventofcode.com/2026/day/4
--------------------------------------
with Ada.Strings.Unbounded;

package Aoc2026_04 is

   function Solve_Part1 return Natural;
   function Solve_Part2 return Natural;

private

   subtype Index is Integer range 1 .. 3983;
   type Strings is array (Index) of Ada.Strings.Unbounded.Unbounded_String;

   function Read_Input return Strings;
   function Read_Input_Without_Newlines return String;

   function Length_Of_Shortest_Repeating_Sequence (S : String) return Positive;

   function Matches (Seq : in out String; Full : String) return Boolean;

end Aoc2026_04;