-- *********************************************************************************************************************
-- *                           (c) 2027 by White Elephant GmbH, Schaffhausen, Switzerland                              *
-- *                                               www.white-elephant.ch                                               *
-- *********************************************************************************************************************
pragma Style_Astronomy;

package Case_06 is

  procedure Run;

  type Information is private;

  function Add_Menu_Item (Handler : access procedure (Item : Information)) return Natural;

  function Add_Menu_Item (Handler : access procedure (Item : Information)) return Boolean;

private

  type Information is new Natural;

end Case_06;
