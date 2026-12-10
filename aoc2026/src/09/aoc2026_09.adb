with Ada.Text_IO;

package body Aoc2026_09 with SPARK_Mode => On is

   package IO renames Ada.Text_IO;

   function Solve_Part1 return Big_Integer is
      New_Inferred : Boolean := True;
   begin
      Read_Input;

      while New_Inferred loop
         New_Inferred := False;

         for Row in Index'Range loop
            for Col in Index'Range loop
               if M (Row, Col) = Trace_Damaged then
                  -- Set to '-' if left and right is a trace pointing to it or up and down block it.
                  if (Connectable_to_Right (Tile_Left_Of (Row, Col)) and
                      Connectable_to_Left (Tile_Right_Of (Row, Col))) or
                     (Blocks_Down (Tile_Above (Row, Col)) and
                      Blocks_Up (Tile_Below (Row, Col)))
                  then
                     M (Row, Col) := Trace_Horizontal;
                     New_Inferred := True;
                  end if;
                  -- Set to '|' if up and down is a trace pointing to it or left and right block it.
                  if (Connectable_to_Down (Tile_Above (Row, Col)) and
                      Connectable_to_Up (Tile_Below (Row, Col))) or
                     (Blocks_Right (Tile_Left_Of (Row, Col)) and
                      Blocks_Left (Tile_Right_Of (Row, Col)))
                  then
                     M (Row, Col) := Trace_Vertical;
                     New_Inferred := True;
                  end if;
                  -- Set to 'F' if down and right point to it or left and up block it.
                  if (Connectable_to_Up (Tile_Below (Row, Col)) and
                      Connectable_to_Left (Tile_Right_Of (Row, Col))) or
                     (Blocks_Right (Tile_Left_Of (Row, Col)) and
                      Blocks_Down (Tile_Above (Row, Col)))
                  then
                     M (Row, Col) := Trace_F;
                     New_Inferred := True;
                  end if;
                  -- Set to '7' if left and down point to it or up and right block to it.
                  if (Connectable_to_Up (Tile_Below (Row, Col)) and
                      Connectable_to_Right (Tile_Left_Of (Row, Col))) or
                     (Blocks_Down (Tile_Above (Row, Col)) and
                      Blocks_Left (Tile_Right_Of (Row, Col)))
                  then
                     M (Row, Col) := Trace_7;
                     New_Inferred := True;
                  end if;
                  -- Set to 'J' if up and left point to it or right and down block it.
                  if (Connectable_to_Down (Tile_Above (Row, Col)) and
                      Connectable_to_Right (Tile_Left_Of (Row, Col))) or
                     (Blocks_Left (Tile_Right_Of (Row, Col)) and
                      Blocks_Up (Tile_Below (Row, Col)))
                  then
                     M (Row, Col) := Trace_J;
                     New_Inferred := True;
                  end if;
                  -- Set to 'L' if up and right point to it or left and down block it.
                  if (Connectable_to_Down (Tile_Above (Row, Col)) and
                      Connectable_to_Left (Tile_Right_Of (Row, Col))) or
                     (Blocks_Right (Tile_Left_Of (Row, Col)) and
                      Blocks_Up (Tile_Below (Row, Col)))
                  then
                     M (Row, Col) := Trace_L;
                     New_Inferred := True;
                  end if;
               end if;
            end loop;
         end loop;
      end loop;

      return Print_Time (M);
   end Solve_Part1;

   function Solve_Part2 return Natural is
   begin
      return 0;
   end Solve_Part2;

   function Tile_Left_Of (Row : Index; Col : Index) return Tile is
   begin
      if Col = Index'First then return Obstacle; else return M (Row, Col - 1); end if;
   end Tile_Left_Of;

   function Tile_Right_Of (Row : Index; Col : Index) return Tile is
   begin
      if Col = Index'Last then return Obstacle; else return M (Row, Col + 1); end if;
   end Tile_Right_Of;

   function Tile_Above (Row : Index; Col : Index) return Tile is
   begin
      if Row = Index'First then return Obstacle; else return M (Row - 1, Col); end if;
   end Tile_Above;

   function Tile_Below (Row : Index; Col : Index) return Tile is
   begin
      if Row = Index'Last then return Obstacle; else return M (Row + 1, Col); end if;
   end Tile_Below;

   function Connectable_to_Left (T : Tile) return Boolean is
   begin
      return (T = Trace_Horizontal) or (T = Trace_7) or (T = Trace_J);
   end Connectable_to_Left;

   function Connectable_to_Right (T : Tile) return Boolean is
   begin
      return (T = Trace_Horizontal) or (T = Trace_F) or (T = Trace_L);
   end Connectable_to_Right;

   function Connectable_to_Up (T : Tile) return Boolean is
   begin
      return (T = Trace_Vertical) or (T = Trace_L) or (T = Trace_J);
   end Connectable_to_Up;

   function Connectable_to_Down (T : Tile) return Boolean is
   begin
      return (T = Trace_Vertical) or (T = Trace_7) or (T = Trace_F);
   end Connectable_to_Down;

   function Blocks_Left (T : Tile) return Boolean is
   begin
      return T = Obstacle or T = Trace_F or T = Trace_L or T = Trace_Vertical;
   end Blocks_Left;

   function Blocks_Right (T : Tile) return Boolean is
   begin
      return T = Obstacle or T = Trace_7 or T = Trace_J or T = Trace_Vertical;
   end Blocks_Right;

   function Blocks_Up (T : Tile) return Boolean is
   begin
      return T = Obstacle or T = Trace_F or T = Trace_7 or T = Trace_Horizontal;
   end Blocks_Up;

   function Blocks_Down (T : Tile) return Boolean is
   begin
      return T = Obstacle or T = Trace_L or T = Trace_J or T = Trace_Horizontal;
   end Blocks_Down;

   function Print_Time (M : Mainboard) return Big_Integer is
      Print_Time : Big_Integer := 0;
   begin
      for Row in Index'Range loop
         for Col in Index'Range loop
            Print_Time := @ + Position_Factor (Row, Col) * (Print_Time_Of (M (Row, Col)));
         end loop;
      end loop;

      return Print_Time;
   end Print_Time;

   function Position_Factor (Row : Index; Col : Index) return Big_Integer is
   begin
      return To_Big_Integer (1 + (Row - 1) + (Col - 1) * 1000);
   end Position_Factor;

   function Print_Time_Of (T : Tile) return Big_Integer is
   begin
      case T is
         when Trace_Vertical   => return 2;
         when Trace_Horizontal => return 3;
         when Trace_F          => return 5;
         when Trace_7          => return 7;
         when Trace_L          => return 11;
         when Trace_J          => return 13;
         when others           => return 0;
      end case;
   end Print_Time_Of;

   procedure Read_Input with SPARK_Mode => Off is
      Input : IO.File_Type;
      Row : Index := 1;
   begin
      -- Open the input file in read mode and walk through it line by line, to fill F.
      IO.Open (File => Input, Mode => IO.In_File, Name => "src/09/input.txt");
      while not IO.End_Of_File (Input) loop
         declare
            Line : constant String := Ada.Text_IO.Get_Line (Input);
         begin
            for Col in Index'Range loop
               case Line (Col) is
                  when '#' =>
                     M (Row, Col) := Obstacle;
                  when '.' =>
                     M (Row, Col) := Trace_Damaged;
                  when '|' =>
                     M (Row, Col) := Trace_Vertical;
                  when '-' =>
                     M (Row, Col) := Trace_Horizontal;
                  when 'F' =>
                     M (Row, Col) := Trace_F;
                  when '7' =>
                     M (Row, Col) := Trace_7;
                  when 'L' =>
                     M (Row, Col) := Trace_L;
                  when 'J' =>
                     M (Row, Col) := Trace_J;
                  when others =>
                     null;
               end case;
            end loop;
            if Row < Index'Last then
               Row := @ + 1;
            end if;
         end;
      end loop;

      Ada.Text_IO.Close (Input);
   end Read_Input;

end Aoc2026_09;