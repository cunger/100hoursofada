--------------------------------------
-- https://adventofcode.com/2026/day/9
--------------------------------------
with Ada.Numerics.Big_Numbers.Big_Integers;
use  Ada.Numerics.Big_Numbers.Big_Integers;

package Aoc2026_09 with SPARK_Mode => On is

   function Solve_Part1 return Big_Integer;
   function Solve_Part2 return Natural;

private

   type Tile is (
      Obstacle,
      Trace_Damaged,
      Trace_Vertical,
      Trace_Horizontal,
      Trace_F,
      Trace_7,
      Trace_L,
      Trace_J
   );

   subtype Index is Integer range 1 .. 140;
   type Mainboard is array (Index, Index) of Tile;

   M : Mainboard;

   function Print_Time (M : Mainboard) return Big_Integer;
   function Print_Time_Of (T : Tile) return Big_Integer;

   function Position_Factor (Row : Index; Col : Index) return Big_Integer;

   function Tile_Left_Of  (Row : Index; Col : Index) return Tile;
   function Tile_Right_Of (Row : Index; Col : Index) return Tile;
   function Tile_Above    (Row : Index; Col : Index) return Tile;
   function Tile_Below    (Row : Index; Col : Index) return Tile;

   function Connectable_to_Left  (T : Tile) return Boolean;
   function Connectable_to_Right (T : Tile) return Boolean;
   function Connectable_to_Up    (T : Tile) return Boolean;
   function Connectable_to_Down  (T : Tile) return Boolean;

   function Blocks_Left  (T : Tile) return Boolean;
   function Blocks_Right (T : Tile) return Boolean;
   function Blocks_Up    (T : Tile) return Boolean;
   function Blocks_Down  (T : Tile) return Boolean;

   procedure Read_Input;

end Aoc2026_09;