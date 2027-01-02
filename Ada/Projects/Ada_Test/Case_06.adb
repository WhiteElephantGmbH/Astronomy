-- *********************************************************************************************************************
-- *                           (c) 2027 by White Elephant GmbH, Schaffhausen, Switzerland                              *
-- *                                               www.white-elephant.ch                                               *
-- *********************************************************************************************************************
pragma Style_Astronomy;

package body Case_06 is

  procedure Run is

    The_Value : Information := 0;

    procedure Define_Element (Item : Information) is
    begin
      The_Value := The_Value + Item;
    end Define_Element;

    The_Number : constant Natural := Add_Menu_Item (Define_Element'access);
    The_Flag   : constant Boolean := Add_Menu_Item (Define_Element'access);

  begin
    pragma Assert (The_Number = 1 and then The_Flag and then The_Value = 3);
  end Run;


  function Add_Menu_Item (Handler : access procedure (Item : Information)) return Natural is
  begin
    Handler (1);
    return 1;
  end Add_Menu_Item;


  function Add_Menu_Item (Handler : access procedure (Item : Information)) return Boolean is
  begin
    Handler (2);
    return True;
  end Add_Menu_Item;

end Case_06;
