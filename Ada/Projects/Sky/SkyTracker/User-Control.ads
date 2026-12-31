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

with Angle;
with Progress;
with PWI4;
with Units;

package User.Control is

  type Left_Button is (Disable, Go_To, Auto_Focus, View, Startup);

  type Right_Button is (Disable, Park, Stop, End_Taking, Unpark, Shutdown);

  procedure Define_Buttons (Left  : Left_Button;
                            Right : Right_Button);

  procedure Define (Group : Gui.Group;
                    Kind  : Units.Telescope_Kind);

  procedure Disable_Handbox;

  procedure Enable_Handbox;

  procedure Show (Moving_Speed : Angle.Value);

  procedure Show (Time_Offset : Units.Time_Offset);

  procedure Hide_Time_Offset;

  procedure Show (Position : Units.M3_Position);

  type Focuser_Goto_Handler is access procedure (Position : PWI4.Microns);

  use type PWI4.Microns;

  procedure Define (Handler      : not null Focuser_Goto_Handler;
                    Min_Position : PWI4.Microns;
                    Max_Position : PWI4.Microns) with Pre => Min_Position < Max_Position;

  procedure Show (Exists   : Boolean;
                  Position : PWI4.Microns;
                  Moving   : Boolean;
                  Enabled  : Boolean);

  Degrees_Delta : constant := 0.01;
  Degrees_Limit : constant := 1000.0 - Degrees_Delta;

  type Degrees is delta Degrees_Delta range -Degrees_Limit .. Degrees_Limit with Small => Degrees_Delta;

  type Rotator_Goto_Handler is access procedure (Position : PWI4.Degrees);

  procedure Define (Handler   : not null Rotator_Goto_Handler;
                    Min_Angle : Degrees;
                    Max_Angle : Degrees) with Pre => Min_Angle < Max_Angle;

  procedure Show (Exists   : Boolean;
                  Position : Degrees;
                  Slewing  : Boolean;
                  Enabled  : Boolean);

  procedure Show (The_Progress : Progress.Percent);

  function Target_Image return String;

  procedure Set_Target (Image : String);

  function Target_Defined return Boolean;

  procedure Set_Description (Image : String);

  procedure Clear_All_Targets;

  procedure Define_New (Targets : Name.Id_List_Access);

  procedure Update_Target_List;

end User.Control;
