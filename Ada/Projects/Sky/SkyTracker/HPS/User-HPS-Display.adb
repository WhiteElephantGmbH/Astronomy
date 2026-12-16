-- *********************************************************************************************************************
-- *                        (c) 2022 .. 2026 by White Elephant GmbH, Schaffhausen, Switzerland                         *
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

with Angle;
with Clock;
with Earth;
with Lx200;
with Objects;
with Refraction;
with Site;
with Space;
with Text;
with Time.Server;

package body User.HPS.Display is

  Target_Ra    : Gui.Value_Box;
  Target_Dec   : Gui.Value_Box;
  Actual_Ra    : Gui.Value_Box;
  Actual_Dec   : Gui.Value_Box;
  Actual_Alt   : Gui.Value_Box;
  Actual_Az    : Gui.Value_Box;
  Pier_Side    : Gui.Value_Box;
  Ra_Axis      : Gui.Value_Box;
  Dec_Axis     : Gui.Value_Box;
  Lmst         : Gui.Value_Box;
  Local_Time   : Gui.Value_Box;
  Air_Pressure : Gui.Value_Box;
  Temperature  : Gui.Value_Box;
  Server_Time  : Gui.Value_Box;
  Clock_Set    : Gui.Value_Box;
  Clock_State  : Gui.Value_Box;
  Mount_State  : Gui.Value_Box;


  procedure Show (Information : Telescope.Display_Data) is

    function Image_Of (The_Value : Refraction.Hectopascal) return String is
    begin
      return Text.Trimmed (The_Value'img) & "hPa";
    end Image_Of;


    function Image_Of (The_Value : Refraction.Celsius) return String is
    begin
      return Text.Trimmed (The_Value'img) & "°C";
    end Image_Of;


    procedure Clear_Actual_Values is
    begin
      Gui.Set_Text (Actual_Dec, "");
      Gui.Set_Text (Actual_Ra, "");
      Gui.Set_Text (Actual_Alt, "");
      Gui.Set_Text (Actual_Az, "");
      Gui.Set_Text (Pier_Side, "");
    end Clear_Actual_Values;

    use type Time.Ut;

    The_Actual_Direction : Earth.Direction;

    procedure Show_Time_Information is
      Info : constant Time.Server.Information := Clock.Actual_Information;
    begin
      if Time.Is_Defined (Info.Clock_Time) then
        Gui.Set_Text (Server_Time, Time.Image_Of (Info.Clock_Time));
        if Info.Clock.Is_Set then
          if Info.Clock.Is_Synchronized then
            Gui.Set_Text (Clock_State, "synchronized");
          else
            Gui.Set_Text (Clock_State, "inaccurate");
          end if;
          if Info.Clock.Is_Set_From_Pc then
            Gui.Set_Text (Clock_Set, "from PC");
          else
            Gui.Set_Text (Clock_Set, "from Mount");
          end if;
        else
          Gui.Set_Text (Clock_State, "undefined");
          Gui.Set_Text (Clock_Set, "");
        end if;
      else
        Gui.Set_Text (Server_Time, "");
      end if;
      if Info.Mount.Is_Connected then
        if Info.Mount.Is_Synchronized then
          Gui.Set_Text (Mount_State, "synchronized");
        else
          Gui.Set_Text (Mount_State, "connected");
        end if;
      else
        Gui.Set_Text (Mount_State, "disconnected");
      end if;
    end Show_Time_Information;

  begin -- Show
    if Space.Direction_Is_Known (Information.Target_Direction) then
      Gui.Set_Text (Target_Dec, Space.Dec_Image_Of (Information.Target_Direction));
      Gui.Set_Text (Target_Ra, Space.Ra_Image_Of (Information.Target_Direction));
    else
      Gui.Set_Text (Target_Dec, "");
      Gui.Set_Text (Target_Ra, "");
    end if;
    if Space.Direction_Is_Known (Information.Actual_Direction) and Site.Is_Defined then
      Gui.Set_Text (Actual_Dec, Space.Dec_Image_Of (Information.Actual_Direction));
      Gui.Set_Text (Actual_Ra, Space.Ra_Image_Of (Information.Actual_Direction));
      The_Actual_Direction := Objects.Direction_Of (Information.Actual_Direction, Time.Lmst);
      Gui.Set_Text (Actual_Alt, Earth.Alt_Image_Of (The_Actual_Direction));
      Gui.Set_Text (Actual_Az, Earth.Az_Image_Of (The_Actual_Direction));
      Gui.Set_Text (Pier_Side, [Information.Mount_Pier_Side]);
    else
      Clear_Actual_Values;
    end if;
    if Space.Direction_Is_Known (Information.Actual_Position) then
      Gui.Set_Text (Dec_Axis, Lx200.Position_Of (Space.Dec_Of (Information.Actual_Position)) & Angle.Degree);
      Gui.Set_Text (Ra_Axis, Lx200.Position_Of (Space.Ra_Of (Information.Actual_Position)) & Angle.Degree);
    else
      Gui.Set_Text (Dec_Axis, "");
      Gui.Set_Text (Ra_Axis, "");
    end if;
    if Information.Universal_Time = Time.Unknown then
      Gui.Set_Text (Lmst, "");
      Gui.Set_Text (Local_Time, "");
    else
      if Site.Is_Defined then
        Gui.Set_Text (Lmst, Time.Image_Of (Time.Lmst_Of (Information.Universal_Time)));
      else
        Gui.Set_Text (Lmst, "");
      end if;
      Gui.Set_Text (Local_Time, Time.Image_Of (Information.Universal_Time, Time_Only => True));
    end if;
    if Refraction.New_Air_Pressure then
      Gui.Set_Text (Air_Pressure, Image_Of (Refraction.Air_Pressure));
    end if;
    if Refraction.New_Temperature then
      Gui.Set_Text (Temperature, Image_Of (Refraction.Temperature));
    end if;
    if Clock.Exists then
      Show_Time_Information;
    end if;
  end Show;


  procedure Define (Group : Gui.Group) is
  begin
    Target_Ra := Gui.Create (Group, Name => "Target RA");
    Target_Dec := Gui.Create (Group, Name => "Target Dec");

    Actual_Ra := Gui.Create (Group, Name => "Actual RA");
    Actual_Dec := Gui.Create (Group, Name => "Actual DEC");

    Actual_Alt := Gui.Create (Group, Name => "Actual Alt");
    Actual_Az := Gui.Create (Group, Name => "Actual Az");

    Pier_Side := Gui.Create (Group, Name => "Pier Side");

    Ra_Axis := Gui.Create (Group, Name => "RA Axis");
    Dec_Axis := Gui.Create (Group, Name => "Dec Axis");

    Lmst := Gui.Create (Group, Name => "LMST");

    Local_Time := Gui.Create (Group, Name => "Local Time");

    Air_Pressure := Gui.Create (Group, Name => "Air Pressure");
    Temperature := Gui.Create (Group, Name => "Temperature");
    if Clock.Exists then
      Server_Time := Gui.Create (Group, Name => "Server UTC");
      Clock_State := Gui.Create (Group, Name => "Clock State");
      Clock_Set := Gui.Create (Group, Name => "Clock set");
      Mount_State := Gui.Create (Group, Name => "Mount State");
    end if;
  end Define;

end User.HPS.Display;
