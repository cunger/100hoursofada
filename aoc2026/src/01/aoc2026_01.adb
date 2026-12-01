with Ada.Text_IO;

package body Aoc2026_01 with SPARK_Mode => On is

   package IO renames Ada.Text_IO;

   function Solve_Part1 return Natural is
      Id_Counts : Counts;
      Id_1, Id_2, Id_3 : Id;
   begin
      Id_Counts := Read_Input;

      -- Find ID with max count, reset, repeat.
      Id_1 := Id_With_Max_Count (Id_Counts);
      Id_Counts (Id_1) := 0;
      Id_2 := Id_With_Max_Count (Id_Counts);
      Id_Counts (Id_2) := 0;
      Id_3 := Id_With_Max_Count (Id_Counts);

      return Id_1 * Id_2 * Id_3;
   end Solve_Part1;

   function Solve_Part2 return Natural is
      Id_Counts : Counts;
      Id_1, Id_2, Id_3 : Id;
   begin
      Id_Counts := Read_Input;

      -- Find ID with min count, reset, repeat.
      Id_1 := Id_With_Min_Count (Id_Counts);
      Id_Counts (Id_1) := 0;
      Id_2 := Id_With_Min_Count (Id_Counts);
      Id_Counts (Id_2) := 0;
      Id_3 := Id_With_Min_Count (Id_Counts);

      return Id_1 * Id_2 * Id_3;
   end Solve_Part2;

   function Read_Input return Counts with SPARK_Mode => Off is
      Input : IO.File_Type;
      Id_Counts : Counts := [others => 0];
   begin
      -- Open the input file in read mode and walk through it line by line.
      IO.Open (File => Input, Mode => IO.In_File, Name => "src/01/input.txt");
      while not IO.End_Of_File (Input) loop
         declare
            Line : constant String := IO.Get_Line (Input);
            Id : constant Integer := Integer'Value (Line);
         begin
            Id_Counts (Id) := @ + 1;
         end;
      end loop;

      Ada.Text_IO.Close (Input);

      return Id_Counts;
   end Read_Input;

   function Id_With_Max_Count (C : Counts) return Id is
      C_Max : Natural := 0;
      I_Max : Id := Id'First;
   begin
      for I in Id'Range loop
         if C (I) > C_Max then
            I_Max := I;
            C_Max := C (I);
         end if;
      end loop;

      return I_Max;
   end Id_With_Max_Count;

   function Id_With_Min_Count (C : Counts) return Id is
      C_Min : Natural := 999;
      I_Min : Id := Id'First;
   begin
      for I in Id'Range loop
         if C (I) > 0 and C (I) < C_Min then
            I_Min := I;
            C_Min := C (I);
         end if;
      end loop;

      return I_Min;
   end Id_With_Min_Count;

end Aoc2026_01;