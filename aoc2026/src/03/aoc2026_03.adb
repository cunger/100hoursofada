with Ada.Text_IO;

package body Aoc2026_03 with SPARK_Mode => On is

   package IO renames Ada.Text_IO;

   function Solve_Part1 return Natural is
      Number_Of_Squares : Natural := 0;
   begin
      Read_Input;

      -- For each possible upper left edge (Row_1, Col_1),
      -- go over all possible upper right edges (Row_1, Col_2)
      -- and check whether the corresponding lower left and
      -- lower right edges exist as well.
      for Row_1 in Index'Range loop
         for Col_1 in Index'Range loop
            if F (Row_1, Col_1) then
               for Col_2 in Col_1 + 1 .. Index'Last loop
                  if F (Row_1, Col_2) and Row_1 + (Col_2 - Col_1) <= Index'Last then
                     declare
                        Row_2 : constant Index := Row_1 + (Col_2 - Col_1);
                     begin
                        if F (Row_2, Col_1) and F (Row_2, Col_2) then
                           Number_Of_Squares := @ + 1;
                        end if;
                     end;
                  end if;
               end loop;
            end if;
         end loop;
      end loop;

      return Number_Of_Squares;
   end Solve_Part1;

   function Solve_Part2 return Natural is
      Number_Of_Squares : Natural := 0;
   begin
      -- For each possible upper left edge (Row_1, Col_1),
      -- go over all possible upper right edges (Row_2, Col_2)
      -- and check whether the corresponding lower left and
      -- lower right edges exist as well.
      for Row_1 in Index'Range loop
         for Col_1 in Index'Range loop
            if F (Row_1, Col_1) then
               for Row_2 in Row_1 .. Restrict_To_Index_Range (Row_1 + Col_1 - 1) loop
                  -- Maximum possible offset to the left is Col_1 - 1,
                  -- so this is the maximum number of rows to go down.
                  for Col_2 in Col_1 + 1 .. Index'Last loop
                     declare
                        Length : constant Natural := Col_2 - Col_1;
                        Offset : constant Natural := Row_2 - Row_1;
                     begin
                        if F (Row_2, Col_2) and Row_2 + Length <= Index'Last then
                           declare
                              Row_3 : constant Index := Row_1 + Length;
                              Row_4 : constant Index := Row_2 + Length;
                              Col_3 : constant Index := Col_1 - Offset;
                              Col_4 : constant Index := Col_2 - Offset;
                           begin
                              if F (Row_3, Col_3) and F (Row_4, Col_4) then
                                 Number_Of_Squares := @ + 1;
                              end if;
                           end;
                        end if;
                     end;
                  end loop;
               end loop;
            end if;
         end loop;
      end loop;

      return Number_Of_Squares;
   end Solve_Part2;

   procedure Read_Input with SPARK_Mode => Off is
      Input : IO.File_Type;
      Row : Index := 1;
   begin
      -- Open the input file in read mode and walk through it line by line, to fill F.
      IO.Open (File => Input, Mode => IO.In_File, Name => "src/03/input.txt");
      while not IO.End_Of_File (Input) loop
         declare
            Line : constant String := Ada.Text_IO.Get_Line (Input);
         begin
            for Col in Line'Range loop
               if Line (Col) = '#' then
                  F (Row, Col) := True;
               end if;
            end loop;
            if Row < Index'Last then
               Row := @ + 1;
            end if;
         end;
      end loop;

      Ada.Text_IO.Close (Input);
   end Read_Input;

   function Restrict_To_Index_Range (N : Natural) return Index is
   begin
      if N < Index'First then
         return Index'First;
      end if;
      if N > Index'Last then
         return Index'Last;
      end if;
      return N;
   end Restrict_To_Index_Range;

end Aoc2026_03;