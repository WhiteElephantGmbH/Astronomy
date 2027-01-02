-- *********************************************************************************************************************
-- *                           (c) 2027 by White Elephant GmbH, Schaffhausen, Switzerland                              *
-- *                                               www.white-elephant.ch                                               *
-- *********************************************************************************************************************
pragma Style_Astronomy;

package body Case_04 is

  type Concrete_Tag is new Dynamic.Cursor_Tag with record
    Base : Natural := 0;
  end record;


  overriding
  function Length (Item     : not null access Concrete_Tag;
                   Var_Name : String;
                   Path     : Dynamic.Path_Type) return Natural is
  begin
    return Item.Base + Var_Name'length + Path(1);
  end Length;


  function Parse (Cursor_Tag : Dyn.Cursor_Tag_Access := Dyn.Null_Cursor_Tag) return Natural is

    function Analyze return Natural is

      function Get_Max return Natural is

        function Get_Max_Lines return Natural is

          function Check return Natural is

            function Max (Name : String;
                          Path : Dynamic.Path_Type) return Natural is
            begin
              return Dynamic.Length (Cursor_Tag, Name, Path);
            end Max;

          begin
            if not Dynamic."=" (Cursor_Tag, Dynamic.Null_Cursor_Tag) then
              declare
                Name : constant String := "Tag";
                L1   : Natural;
                L2   : Natural;
              begin
                L1 := Dynamic.Length (Cursor_Tag, Name, Path => [1]);
                L2 := Max (Name, [1]);
                pragma Assert (L1 = L2);
                return L1;
              end;
            end if;
            return 0;
          end Check;

        begin
          return Check;
        end Get_Max_Lines;

      begin
        return Get_Max_Lines;
      end Get_Max;

    begin
      return Get_Max;
    end Analyze;

  begin
    return Analyze;
  end Parse;


  procedure Run is
    The_Tag : constant Dynamic.Cursor_Tag_Access := new Concrete_Tag;
    L1      : constant Natural := Parse (The_Tag);
    L0      : constant Natural := Parse;
  begin
    pragma Assert (L1 = 4);
    pragma Assert (L0 = 0);
  end Run;

end Case_04;
