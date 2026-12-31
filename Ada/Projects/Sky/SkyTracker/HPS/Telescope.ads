-- *********************************************************************************************************************
-- *                       (c) 2022 .. 2026 by White Elephant GmbH, Schaffhausen, Switzerland                          *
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

with Alignment;
with Angle;
with Name;
with Space;
with Ten_Micron;
with Time;
with Units;

package Telescope is

  type Operation_Mode is (Normal, Building_Pointing_Model, Taking_Darks, Taking_Flats, Acquiring);

  subtype Taking_Operation is Operation_Mode range Taking_Darks .. Acquiring;

  subtype State is Ten_Micron.State;

  subtype Error_State is Ten_Micron.Error_State;

  subtype Transit_State is Ten_Micron.Transit_State;

  use all type State;

  type Display_Data is record
    Target_Direction : Space.Direction;
    Actual_Direction : Space.Direction;
    Actual_Position  : Space.Direction;
    Mount_Pier_Side  : Character := Ten_Micron.Undefined_Pier;
    Moving_Speed     : Angle.Value := Angle.Zero;
    Universal_Time   : Time.Ut := Time.Unknown;
    Time_Delta       : Units.Time_Offset;
  end record;

  type Setup_Data is record
    Align_Points      : Natural := 0;
    Alignment_Info    : Alignment.Information;
    Picture_Direction : Space.Direction;
  end record;

  type Data is record
    Status             : State := Disconnected;
    Mode               : Operation_Mode := Normal;
    Processing_Enabled : Boolean := False;
    Parameters_Enabled : Boolean := False;
    Has_Time_Control   : Boolean := False;
    Target_Is_Sun      : Boolean := False;
    To_Display         : Display_Data;
    To_Setup           : Setup_Data;
  end record;

  type Information_Update_Handler is access procedure;

  procedure Start (Update_Handler : Information_Update_Handler);

  type Get_Space_Access is new Name.Get_Space_Access;

  procedure Define_Space_Access (Get_Direction : Get_Space_Access;
                                 The_Id        : Name.Id);

  procedure Align;

  procedure Go_To;

  procedure Start_New_Model;

  procedure View;

  procedure Take_Darks;

  procedure Take_Flats;

  procedure End_Taking;

  procedure Prepare_Tle;

  procedure Park;

  procedure Start_Auto_Focus;

  procedure Stop;

  procedure Unpark;

  function Information return Data;

  procedure Close;

end Telescope;
