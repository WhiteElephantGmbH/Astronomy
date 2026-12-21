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

with Telescope;

package User.HPS is

  type Action is (Define_Catalog, Define_Target, Update,
                  Go_To, View, Auto_Focus_Start, Start_New_Model, Align, Take_Darks, Take_Flats, End_Taking,
                  Park, Stop, Unpark, Close);

  subtype Command_Action is Action range Go_To .. Close;

  subtype Button_Action is Action range Go_To .. Unpark;

  type Action_Handler is access procedure (The_Action : Action);

  type Setup_Command is (Auto_Focus, Build_Pointing_Model);

  subtype Setup_Command_No_Fucuser is Setup_Command range Build_Pointing_Model .. Setup_Command'last;

  procedure Show (Information : Telescope.Data);

  procedure Show_Target (Id : Name.Id);

  procedure Goto_Target (Id : Name.Id);

  procedure Execute (The_Startup_Handler     : not null access procedure;
                     The_Action_Handler      : Action_Handler;
                     The_Termination_Handler : not null access procedure);

  procedure Signal_Define_Target;

  procedure Signal_Goto;

  procedure Signal_View;

  procedure Signal_Stop;

  procedure Signal_Take_Flats;

  procedure Signal_Take_Darks;

  procedure Signal_End_Taking;

  procedure Signal_Park;

  procedure Signal_Unpark;

  function In_Setup_Mode return Boolean;

private

  Setup_Command_Is_Active : Boolean := False;

  function Processing_Enabled return Boolean;

  procedure Set_New_Setup_Command;

  procedure Signal_Action (The_Action : Action);

end User.HPS;
