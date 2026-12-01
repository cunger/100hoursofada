--------------------------------------
-- https://adventofcode.com/2026/day/1
--------------------------------------

package Aoc2026_01 with SPARK_Mode => On is

   function Solve_Part1 return Natural;
   function Solve_Part2 return Natural;

private

   subtype Id is Positive range 100 .. 999;

   type Counts is array (Id) of Natural;
   -- index: three-digit ID
   -- value: number of times the ID occurs in the input

   function Read_Input return Counts;

   function Id_With_Max_Count (C : Counts) return Id;
   function Id_With_Min_Count (C : Counts) return Id;

end Aoc2026_01;