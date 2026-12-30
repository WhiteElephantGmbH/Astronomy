-- *********************************************************************************************************************
-- *                           (c) 2026 by White Elephant GmbH, Schaffhausen, Switzerland                              *
-- *                                               www.white-elephant.ch                                               *
-- *********************************************************************************************************************
pragma Style_Astronomy;

pragma Build (Description => "Test for the package Strings",
              Version     => (1, 0, 0, 1),
              Kind        => Console,
              Icon        => False,
              Compiler    => "GNAT\14.2");

procedure Ada_Test is

  type Information is record
    Count : Natural;
    Min   : Natural;
    Max   : Natural;
  end record;

  type Information_Access is access all Information;

  type Tag is record
    Data : Information_Access;
  end record;

  The_Tag : constant Tag := (Data => new Information'(Count => 0, Min => 0, Max => 0));

  The_Data : Information := (Count => 0, Min => 0, Max => 0);

  type Root is tagged record
    Count : Natural;
  end record;

  type Extended is new Root with record
    Value : Natural;
  end record;

  The_Root : constant Root := (Count => 1);

  The_Extended : Extended := (The_Root with Value => 2);

begin
  -- Delta aggregate with a dereferenced assignment target.
  The_Tag.Data.all := (@ with delta
                       Count => @.Count + 1,
                       Min   => Natural'min (@.Min, 1),
                       Max   => Natural'max (@.Max, 1));

  -- Delta aggregate with an explicitly named base expression.
  The_Data := (The_Tag.Data.all with delta Count => 2);

  -- The ordinary target name, record aggregate and extension aggregate.
  The_Data.Count := @ + 1;
  The_Data := (Count => @.Count, Min => @.Min, Max => @.Max);
  The_Extended := (The_Root with Value => The_Data.Count);

  pragma Assert (The_Tag.Data.Count = 1);
  pragma Assert (The_Data.Count = 3);
  pragma Assert (The_Extended.Value = 3);
end Ada_Test;
