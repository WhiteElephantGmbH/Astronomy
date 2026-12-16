-- *********************************************************************************************************************
-- *                            (c) 2026 by White Elephant GmbH, Schaffhausen, Switzerland                             *
-- *                                               www.white-elephant.ch                                               *
-- *                                                                                                                   *
-- *    This program is free software; you can redistribute it and/or modify it under the terms of the GNU General     *
-- *    Public License as published by the Free Software Foundation; either version 2 of the License, or               *
-- *    (at your option) any later version.                                                                            *
-- *                                                                                                                   *
-- *    This program is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the     *
-- *    implied warranty of MERCHANTABILITY or FITNESS for A PARTICULAR PURPOSE. See the GNU General Public License    *
-- *    for more details.                                                                                              *
-- *                                                                                                                   *
-- *    You should have received a copy of the GNU General Public License along with this program; if not, write to    *
-- *    the Free Software Foundation, Inc., 51 Franklin Street, Fifth Floor, Boston, MA 02110-1301 USA.                *
-- *********************************************************************************************************************
pragma Style_Astronomy;

with Focal;
with Focuser_Client;
with Celestron.Focuser;

package body User.HPS.Focuser is

  The_Group      : Gui.Group;
  Rate_Value     : Gui.Value_Box;
  Position_Value : Gui.Value_Box;

  Undefined : constant Natural := Natural'last;

  The_Rate     : Natural := Undefined;
  The_Position : Natural := Undefined;

  procedure Show (Data : Celestron.Focuser.Data) is
  begin
    if Data.Exists then
      if The_Rate /= Data.Speed then
        The_Rate := Data.Speed;
        Gui.Set_Text (Rate_Value, Celestron.Focuser.Image_Of (The_Rate));
      end if;
      if The_Position /= Data.Position then
        The_Position := Data.Position;
        Gui.Set_Text (Position_Value, Focal.Image_Of (The_Position));
      end if;
      if Gui.Is_Hidden (The_Group) then
        Gui.Show (The_Group);
      end if;
    else
      The_Rate := Undefined;
      The_Position := Undefined;
      if not Gui.Is_Hidden (The_Group) then
        Gui.Hide (The_Group);
      end if;
    end if;
  end;


  procedure Show is
  begin
    if Focuser_Client.Server_Exists then
      Show (Focuser_Client.Actual_Data);
    end if;
  end Show;


  procedure Decrease_Rate is
  begin
    Show (Focuser_Client.Execute (Celestron.Focuser.Decrease_Rate));
  end Decrease_Rate;


  procedure Increase_Rate is
  begin
    Show (Focuser_Client.Execute (Celestron.Focuser.Increase_Rate));
  end Increase_Rate;


  procedure Move_In (Event : Gui.Button_Event) is
  begin
    case Event is
    when Gui.Pressed =>
      Show (Focuser_Client.Execute (Celestron.Focuser.Move_In));
    when Gui.Released =>
      Show (Focuser_Client.Execute (Celestron.Focuser.Stop));
    end case;
  end Move_In;


  procedure Move_Out (Event : Gui.Button_Event) is
  begin
    case Event is
    when Gui.Pressed =>
      Show (Focuser_Client.Execute (Celestron.Focuser.Move_Out));
    when Gui.Released =>
      Show (Focuser_Client.Execute (Celestron.Focuser.Stop));
    end case;
  end Move_Out;


  procedure Define (Group : Gui.Group) is
    Rate     : Gui.Group;
    Position : Gui.Group;
  begin
    if Focuser_Client.Server_Exists then
      The_Group := Gui.Create (Group, Gui.Horizontal, "Focuser", Equal_Cells => False);
      Rate := Gui.Create (The_Group, Gui.Horizontal, "Rate", Equal_Cells => False);
      Gui.Create (Rate, Gui.Goto_Left,
                  Handler     => Decrease_Rate'unrestricted_access,
                  Button_Size => Button_Size);
      Rate_Value := Gui.Create_Value (Rate, Minimum_Width => 20);
      Gui.Create (Rate, Gui.Goto_Right,
                  Handler     => Increase_Rate'unrestricted_access,
                  Button_Size => Button_Size);
      Position := Gui.Create (The_Group, Gui.Horizontal, "Position", Equal_Cells => False);
      Gui.Create (Position, Gui.Arrow_Left,
                  Handler     => Move_In'unrestricted_access,
                  Button_Size => Button_Size);
      Position_Value := Gui.Create_Value (Position, Minimum_Width => 50);
      Gui.Create (Position, Gui.Arrow_Right,
                  Handler     => Move_Out'unrestricted_access,
                  Button_Size => Button_Size);
      Gui.Hide (The_Group);
    end if;
  end Define;

end User.HPS.Focuser;
