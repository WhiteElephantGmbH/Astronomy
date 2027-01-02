-- *********************************************************************************************************************
-- *                       (c) 2026 .. 2027 by White Elephant GmbH, Schaffhausen, Switzerland                          *
-- *                                               www.white-elephant.ch                                               *
-- *********************************************************************************************************************
pragma Style_Astronomy;

package body Case_01 is

  generic
    type Action is access procedure;
    type Query is access function (Value : Natural) return Natural;
    type Protected_Action is access protected procedure (Unused : in out Natural);
    type Protected_Query is access protected function (Unused : Natural) return Natural;
  package Generic_Test is

    procedure Execute (Do_Action           :     Action;
                       Get_Value           :     Query;
                       Do_Protected_Action :     Protected_Action;
                       Get_Protected_Value :     Protected_Query;
                       Result              : out Natural);

  end Generic_Test;


  package body Generic_Test is

    procedure Execute (Do_Action           :     Action;
                       Get_Value           :     Query;
                       Do_Protected_Action :     Protected_Action;
                       Get_Protected_Value :     Protected_Query;
                       Result              : out Natural) is
      The_Value : Natural := 2;
    begin
      Do_Action.all;
      The_Value := Get_Value.all (The_Value);
      pragma Assert (The_Value = 4);

      Do_Protected_Action.all (The_Value);
      pragma Assert (The_Value = 7);

      Result := Get_Protected_Value.all (The_Value);
    end Execute;

  end Generic_Test;


  The_Count : Natural := 0;


  procedure Increment is
  begin
    The_Count := The_Count + 1;
  end Increment;


  function Double (Value : Natural) return Natural is
  begin
    return Value * 2;
  end Double;


  protected The_Handler is
    procedure Add (Value : in out Natural);
    function Result (Value : Natural) return Natural;
  end The_Handler;


  protected body The_Handler is

    procedure Add (Value : in out Natural) is
    begin
      Value := Value + 3;
    end Add;


    function Result (Value : Natural) return Natural is
    begin
      return Value + 4;
    end Result;

  end The_Handler;


  type Action_Access is access procedure;
  type Query_Access is access function (Value : Natural) return Natural;
  type Protected_Action_Access is access protected procedure (Unused : in out Natural);
  type Protected_Query_Access is access protected function (Unused : Natural) return Natural;

  package Test is new Generic_Test (Action_Access,
                                    Query_Access,
                                    Protected_Action_Access,
                                    Protected_Query_Access);


  procedure Run is
    The_Result : Natural;
  begin
    The_Count := 0;
    Test.Execute (Do_Action           => Increment'access,
                  Get_Value           => Double'access,
                  Do_Protected_Action => The_Handler.Add'access,
                  Get_Protected_Value => The_Handler.Result'access,
                  Result              => The_Result);

    pragma Assert (The_Count = 1);
    pragma Assert (The_Result = 11);
  end Run;

end Case_01;
