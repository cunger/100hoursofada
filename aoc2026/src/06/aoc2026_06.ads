--------------------------------------
-- https://adventofcode.com/2026/day/6
--------------------------------------

package Aoc2026_06 with SPARK_Mode => On is

   function Solve_Part1 return Natural;
   function Solve_Part2 return Natural;

private

   subtype Vertex is Natural range 1 .. 2026;

   type Edge is record
      V1 : Vertex;
      V2 : Vertex;
   end record;

   type Vertex_List is array (1 .. 1681) of Vertex;
   type Edge_List is array (1 .. 3280) of Edge;

   -- Corner vertices (with only two connections)
   E1 : constant Vertex := 67;
   E2 : constant Vertex := 688;
   E3 : constant Vertex := 889;
   E4 : constant Vertex := 1017;

   function Read_Vertexes return Vertex_List;
   function Read_Edges return Edge_List;

   type Distance_Val is range 0 .. 65_535; for Distance_Val'Size use 16;
   type Distance_Map is array (Vertex'Range, Vertex'Range) of Distance_Val;

   procedure Floyd_Warshall (Vertexes : Vertex_List; Edges : Edge_List);

end Aoc2026_06;