with Ada.Containers.Ordered_Sets;
with Ada.Strings;
with Ada.Strings.Fixed;
with Ada.Strings.Maps;
with Ada.Strings.Unbounded; use Ada.Strings.Unbounded;

package body Aoc2026_05 is

   function Str (I : Integer) return String;
   function Str (I : Integer) return String is
   begin
      return Ada.Strings.Fixed.Trim (I'Image, Ada.Strings.Left);
   end Str;

   function Press_Button (B : Button; Input : String) return String is
   begin
      case B is
         when Append_4 =>
            if Input = "0" then return "4"; else return Input & "4"; end if;
         when Append_7 =>
            if Input = "0" then return "7"; else return Input & "7"; end if;
         when Bksp =>
            if Input'Length = 1 then
               return "0";
            else
               return Input (Input'First .. Input'Last - 1);
            end if;
         when Divide_By_2 =>
            return Str ((Integer'Value (Input)) / 2);
         when Multiply_By_6 =>
            return Str ((Integer'Value (Input)) * 6);
         when Multiply_By_9 =>
            return Str ((Integer'Value (Input)) * 9);
         when Oct =>
            declare
               Rest   : Natural := Natural'Value (Input);
               Result : Natural := 0;
               Place  : Natural := 1;
            begin
               while Rest > 0 loop
                  Result := Result + (Rest mod 8) * Place;
                  Rest   := Rest / 8;
                  Place  := Place * 10;
               end loop;
               return Str (Result);
            end;
         when Replace_0_By_9 =>
            return Ada.Strings.Fixed.Translate (Input, Ada.Strings.Maps.To_Mapping (From => "0", To => "9"));
         when Replace_1_By_9 =>
            return Ada.Strings.Fixed.Translate (Input, Ada.Strings.Maps.To_Mapping (From => "1", To => "9"));
      end case;
   end Press_Button;

   package Displays is new Ada.Containers.Ordered_Sets (
      Element_Type => Unbounded_String
   );

   function Solve_Part1 return Natural is
      Start : constant Unbounded_String := To_Unbounded_String ("0");
      Possibilities : Displays.Set;
      Sum : Natural := 0;
   begin
      Possibilities.Insert (Start);

      -- one button press
      for B in Button loop
         Possibilities.Include (To_Unbounded_String (
            Press_Button (B, "0")
         ));
      end loop;

      -- two button presses
      for B1 in Button loop
         for B2 in Button loop
            Possibilities.Include (To_Unbounded_String (
               Press_Button (B2, Press_Button (B1, "0"))
            ));
         end loop;
      end loop;

      -- three button presses
      for B1 in Button loop
         for B2 in Button loop
            for B3 in Button loop
               Possibilities.Include (To_Unbounded_String (
                  Press_Button (B3, Press_Button (B2, Press_Button (B1, "0")))
               ));
            end loop;
         end loop;
      end loop;

      for P of Possibilities loop
         Sum := @ + Integer'Value (To_String (P));
      end loop;

      return Sum;
   end Solve_Part1;

   function Solve_Part2 return Natural is
      Start : constant Unbounded_String := To_Unbounded_String ("0");
      Possibilities : Displays.Set;
      Sum : Natural := 0;
   begin
      Possibilities.Insert (Start);

      -- Apply all buttons to all possible displays,
      -- until no new outputs with length <= 4 are generated.
      while True loop
         declare
            New_Possibilities : Displays.Set;
         begin
            for P of Possibilities loop
               for B in Button loop
                  declare
                     Output : constant String := Press_Button (B, To_String (P));
                  begin
                     if Output'Length <= 4 then
                        New_Possibilities.Include (To_Unbounded_String (Output));
                     end if;
                  end;
               end loop;
            end loop;

            if New_Possibilities.Is_Subset (Possibilities) then
               exit;
            end if;

            for P of New_Possibilities loop
               Possibilities.Include (P);
            end loop;
         end;
      end loop;

      for P of Possibilities loop
         Sum := @ + Integer'Value (To_String (P));
      end loop;

      return Sum;
   end Solve_Part2;


end Aoc2026_05;