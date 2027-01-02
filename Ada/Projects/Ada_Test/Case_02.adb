-- *********************************************************************************************************************
-- *                       (c) 2026 .. 2027 by White Elephant GmbH, Schaffhausen, Switzerland                          *
-- *                                               www.white-elephant.ch                                               *
-- *********************************************************************************************************************
pragma Style_Astronomy;

with Ada.Containers.Ordered_Maps;

package body Case_02 is

  type Key is record
    Value : Positive;
  end record;

  function "<" (Left, Right : Key) return Boolean is (Left.Value < Right.Value);

  type Information is record
    Camera_Exposure : Integer;
    Picture_Tones   : Integer;
  end record;

  package Data is new Ada.Containers.Ordered_Maps (Key, Information);

  type Persistent_Data is record
    Storage : aliased Data.Map;
  end record;

  Persistent_Items : Persistent_Data;

  The_Map : Data.Map renames Persistent_Items.Storage;

  The_Cursor : Data.Cursor;
  Actual_Key : constant Key := (Value => 1);
  Is_Inserted : Boolean;

  type Information_Array is array (Positive range <>) of Information;

  The_Array : Information_Array(1..1) := [others => (0, 0)];

  Value : Integer;

  procedure Run is
  begin
    The_Map.Insert (Actual_Key, (Camera_Exposure => 0, Picture_Tones => 0), The_Cursor, Is_Inserted);

    -- Generalized indexing by cursor and key, alternating the overloads.
    The_Map(The_Cursor).Camera_Exposure := 10;
    The_Map(Actual_Key).Picture_Tones := 20;
    The_Map(The_Cursor).Picture_Tones := 30;
    The_Map(Actual_Key).Camera_Exposure := 40;

    -- Reading components and ordinary array indexing must still work.
    Value := The_Map(The_Cursor).Camera_Exposure;
    The_Array(1).Camera_Exposure := Value;
    Value := The_Map(Actual_Key).Picture_Tones;
    The_Array(1).Picture_Tones := Value;

    -- The explicit Element function must still resolve.
    pragma Assert (Is_Inserted);
    pragma Assert (The_Array(1).Camera_Exposure = Data.Element(The_Cursor).Camera_Exposure);
    pragma Assert (The_Array(1).Picture_Tones = Data.Element(The_Cursor).Picture_Tones);
  end Run;

end Case_02;
