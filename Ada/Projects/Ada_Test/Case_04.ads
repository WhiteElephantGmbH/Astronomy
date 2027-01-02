-- *********************************************************************************************************************
-- *                           (c) 2027 by White Elephant GmbH, Schaffhausen, Switzerland                              *
-- *                                               www.white-elephant.ch                                               *
-- *********************************************************************************************************************
pragma Style_Astronomy;

package Case_04 is

  package Dynamic is

    type Cursor_Tag is abstract tagged private;

    type Cursor_Tag_Access is access all Cursor_Tag'class;

    type Path_Type is array (Positive range <>) of Natural;

    function Length (Item     : not null access Dynamic.Cursor_Tag;
                     Var_Name : String;
                     Path     : Dynamic.Path_Type) return Natural is abstract;

    Null_Cursor_Tag : constant Cursor_Tag_Access;

  private

    type Cursor_Tag is abstract tagged null record;

    Null_Cursor_Tag : constant Cursor_Tag_Access := null;

  end Dynamic;

  package Dyn renames Dynamic;

  function Parse (Cursor_Tag : Dyn.Cursor_Tag_Access := Dyn.Null_Cursor_Tag) return Natural;

  procedure Run;

end Case_04;
