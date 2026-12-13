with Ada.Strings.Unbounded;
use  Ada.Strings.Unbounded;

package body Aoc2026_08 with SPARK_Mode => On is

   function Reverse_Slice (S : Unbounded_String; From : Positive; To : Positive) return String;

   function Solve_Part1 return String is
      Pass_Start  : constant Positive := 1506;
      Pass_Length : constant Positive := 16;
      Phrase : Unbounded_String := To_Unbounded_String ("kjfvqbtp");
      Length : Positive := 8;
      N      : Positive := 1;
   begin
      while Length < Pass_Start + Pass_Length loop
         Phrase := @ & Reverse_Slice (Phrase, N, N + N - 1);
         Length := @ + N;
         N      := @ + 1;
      end loop;

      return Slice (Phrase, Pass_Start, Pass_Start + Pass_Length - 1);
   end Solve_Part1;

   function Solve_Part2 return String is
      -- Pass_Start := 100000000001506;
      -- Pass_Length := 16;
   begin
      return "Fnord";
   end Solve_Part2;

   function Reverse_Slice (S : Unbounded_String; From : Positive; To : Positive) return String is
      Original : constant String := Slice (S, From, To);
      Reversed : String (Original'Range);
   begin
      for I in Original'Range loop
         Reversed (Original'First + Original'Last - I) := Original (I);
      end loop;
      return Reversed;
   end Reverse_Slice;

end Aoc2026_08;