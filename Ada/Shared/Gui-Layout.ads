private package Gui.Layout is

  type Direction is (Horizontal, Vertical);

  type Size is record
    Width  : Natural := 0;
    Height : Natural := 0;
  end record;

  type Rectangle is record
    X, Y          : Integer := 0;
    Width, Height : Natural := 0;
  end record;

  type Node is private;
  type Element is access Node;

  function Group_Element (Arrangement   : Direction;
                          Gap           : Natural := 0;
                          Margin        : Natural := 0;
                          Weight        : Natural := 1;
                          Equal_Cells   : Boolean := False;
                          Aspects_Ratio : Float := 0.0;
                          Minimum_Width : Natural := 0;
                          Top_Margin    : Integer := -1) return Element;

  function Control (Min    : Size;
                    Weight : Natural := 0) return Element;

  procedure Append (Parent        : Element;
                    Child_Element : Element);

  procedure Set_Enabled (Item : Element; Enabled : Boolean);

  function Is_Enabled (Item : Element) return Boolean;

  procedure Set_Hidden (Item : Element; Hidden : Boolean);

  function Is_Hidden (Item : Element) return Boolean;

  procedure Align_Title (Row : Element);

  function Minimum (Item : Element) return Size;

  procedure Arrange (Item : Element; Area : Rectangle);

  function Bounds (Item : Element) return Rectangle;

private

  type Node is record
    Is_Group     : Boolean := False;
    Enabled      : Boolean := True;
    Hidden       : Boolean := False;
    Has_Title    : Boolean := False;
    Arrangement  : Direction := Vertical;
    Gap          : Natural := 0;
    Margin       : Natural := 0;
    Top_Margin   : Natural := 0;
    Weight       : Natural := 0;
    Equal_Cells  : Boolean := False;
    Aspect_Ratio : Float := 0.0;
    Required     : Size;
    Area         : Rectangle;
    Parent       : Element;
    First        : Element;
    Last         : Element;
    Next         : Element;
  end record;

end Gui.Layout;
