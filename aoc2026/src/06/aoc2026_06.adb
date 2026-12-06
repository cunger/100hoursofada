with Ada.Text_IO;
with Util.Strings;

package body Aoc2026_06 with SPARK_Mode => On is

   package IO renames Ada.Text_IO;

   Distance : Distance_Map := [others => [others => 10_000]];

   function Solve_Part1 return Natural is
      Vertexes : Vertex_List := Read_Vertexes;
      Edges    : Edge_List   := Read_Edges;
   begin
      Floyd_Warshall (Vertexes, Edges);

      for Index in Vertexes'Range loop
         declare
            V : constant Vertex := Vertexes (Index);
         begin
            if Distance (V, E1) = Distance (V, E2) and
               Distance (V, E2) = Distance (V, E3) and
               Distance (V, E3) = Distance (V, E4)
            then
               return V;
            end if;
         end;
      end loop;

      return 0;
   end Solve_Part1;

   function Solve_Part2 return Natural is
   begin
      return 0;
   end Solve_Part2;

   procedure Floyd_Warshall (Vertexes : Vertex_List; Edges : Edge_List) is
   begin
      for Index in Vertexes'Range loop
         declare
            V : constant Vertex := Vertexes (Index);
         begin
            Distance (V, V) := 0;
         end;
      end loop;

      for Index in Edges'Range loop
         declare
            V1 : constant Vertex := Edges (Index).V1;
            V2 : constant Vertex := Edges (Index).V2;
         begin
            Distance (V1, V2) := 1;
            Distance (V2, V1) := 1;
         end;
      end loop;

      for K_Index in Vertexes'Range loop
         for I_Index in Vertexes'Range loop
            for J_Index in Vertexes'Range loop
               declare
                  K : constant Vertex := Vertexes (K_Index);
                  I : constant Vertex := Vertexes (I_Index);
                  J : constant Vertex := Vertexes (J_Index);
               begin
                  if Distance (I, J) >  Distance (I, K) + Distance (K, J) then
                     Distance (I, J) := Distance (I, K) + Distance (K, J);
                  end if;
               end;
            end loop;
         end loop;
      end loop;
   end Floyd_Warshall;

   function Read_Vertexes return Vertex_List with SPARK_Mode => Off is
      Input    : IO.File_Type;
      Vertexes : Vertex_List;
      Cursor   : Natural := 1;
   begin
      -- Open the input file in read mode and walk through it line by line.
      IO.Open (File => Input, Mode => IO.In_File, Name => "src/06/vertexes.txt");
      while not IO.End_Of_File (Input) loop
         declare
            Line : constant String := IO.Get_Line (Input);
         begin
            exit when Line'Length = 0;
            Vertexes (Cursor) := Vertex'Value (Line);
            Cursor := @ + 1;
         end;
      end loop;

      Ada.Text_IO.Close (Input);

      return Vertexes;
   end Read_Vertexes;

   function Read_Edges return Edge_List with SPARK_Mode => Off is
      Input  : IO.File_Type;
      Edges  : Edge_List;
      Cursor : Natural := 1;
   begin
      -- Open the input file in read mode and walk through it line by line.
      IO.Open (File => Input, Mode => IO.In_File, Name => "src/06/edges.txt");
      while not IO.End_Of_File (Input) loop
         declare
            Line : constant String := IO.Get_Line (Input);
            Index_Dash : constant Natural := Util.Strings.Index (Line, '-', From => Line'First);
            Left  : constant String := Line (Line'First .. Index_Dash - 1);
            Right : constant String := Line (Index_Dash + 1 .. Line'Last);
         begin
            exit when Line'Length = 0;
            Edges (Cursor) := (Vertex'Value (Left), Vertex'Value (Right));
            Cursor := @ + 1;
         end;
      end loop;

      Ada.Text_IO.Close (Input);

      return Edges;
   end Read_Edges;

end Aoc2026_06;