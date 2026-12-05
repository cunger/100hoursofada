with Ada.Strings.Unbounded; use Ada.Strings.Unbounded;
with Ada.Text_IO;

package body Aoc2026_04 is

   package IO renames Ada.Text_IO;

   function Solve_Part1 return Natural is
      Inputs : constant Strings := Read_Input;
      Total  : Natural := 0;
   begin
      for I in Inputs'Range loop
         Total := @ + Length_Of_Shortest_Repeating_Sequence (To_String (Inputs (I)));
      end loop;

      return Total;
   end Solve_Part1;

   function Solve_Part2 return Natural is
      Input : constant String := Read_Input_Without_Newlines;
   begin
      return Length_Of_Shortest_Repeating_Sequence (Input);
   end Solve_Part2;

   function Length_Of_Shortest_Repeating_Sequence (S : String) return Positive is
   begin
      for I in S'Range loop
         declare
            Seq : String := S (S'First .. I);
         begin
            if Matches (Seq, S) then
               return Seq'Length;
            end if;
         end;
      end loop;

      return S'Length;
   end Length_Of_Shortest_Repeating_Sequence;

   function Matches (Seq : in out String; Full : String) return Boolean is
      I_Seq, I_Full : Natural := 0;
   begin
      while I_Full < Full'Length loop
         -- If we're at the end of the sequence, start again to repeat it.
         if I_Seq = Seq'Length then
            I_Seq := 0;
         end if;

         -- Try to match the characters in sequence and full string.
         declare
            CS : constant Character := Seq (Seq'First + I_Seq);
            CF : constant Character := Full (Full'First + I_Full);
         begin
            -- If there's a conflict, they don't match.
            if CS /= '?' and CF /= '?' and CS /= CF then
               return False;
            end if;
            -- If sequence contains a '?' and Full contains a character,
            -- fix the former to the latter.
            if CS = '?' and CF /= '?' then
               Seq (Seq'First + I_Seq) := CF;
            end if;
            -- Move to next index.
            I_Seq  := @ + 1;
            I_Full := @ + 1;
         end;
      end loop;

      return True;
   end Matches;

   function Read_Input return Strings is
      Input  : IO.File_Type;
      Output : Strings;
      Cursor : Index := 1;
   begin
      -- Open the input file in read mode and walk through it line by line.
      IO.Open (File => Input, Mode => IO.In_File, Name => "src/04/input.txt");
      while not IO.End_Of_File (Input) loop
         Output (Cursor) := To_Unbounded_String (IO.Get_Line (Input));
         if Cursor < Index'Last then
            Cursor := @ + 1;
         end if;
      end loop;

      IO.Close (Input);

      return Output;
   end Read_Input;

   function Read_Input_Without_Newlines return String is
      Input  : IO.File_Type;
      Output : Unbounded_String;
   begin
      -- Open the input file in read mode and walk through it line by line.
      IO.Open (File => Input, Mode => IO.In_File, Name => "src/04/input.txt");
      while not IO.End_Of_File (Input) loop
         Append (Output, IO.Get_Line (Input));
      end loop;

      IO.Close (Input);

      return To_String (Output);
   end Read_Input_Without_Newlines;

end Aoc2026_04;