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
with Units;

package User.Control is

  type Left_Button is (Disable, Go_To, Auto_Focus, View, Startup);

  type Right_Button is (Disable, Park, Stop, Unpark, Shutdown);

  procedure Define_Buttons (Left  : Left_Button;
                            Right : Right_Button);

  procedure Define_Page (Group     : Gui.Group;
                         Telescope : Units.Telescope_Model := Units.Unknown);

  procedure Disable_Handbox;

  procedure Enable_Handbox;

  procedure Show (Moving_Speed : Angle.Value);

  procedure Disable_M3;

  procedure Enable_M3;

  procedure Show (Position : Units.M3_Position);

  procedure Show (The_Progress : Progress.Percent);

  function Target_Image return String;

  procedure Set_Target (Image : String);

  function Target_Defined return Boolean;

  procedure Set_Description (Image : String);

  procedure Clear_All_Targets;

  procedure Define_New (Targets : Name.Id_List_Access);

  procedure Update_Target_List;

end User.Control;
