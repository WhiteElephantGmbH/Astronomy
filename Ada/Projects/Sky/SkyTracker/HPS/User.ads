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

with Error;
with Name;
with Telescope;

private with Traces;

package User is

  type Action is (Define_Catalog, Define_Target, Update,
                  Go_To, View, Auto_Focus_Start, Start_New_Model, Align, Take_Darks, Take_Flats, Park, Stop, Unpark,
                  Close);

  subtype Command_Action is Action range Go_To .. Close;

  subtype Button_Action is Action range Go_To .. Unpark;

  type Action_Handler is access procedure (The_Action : Action);

  type Setup_Command is (Auto_Focus, Build_Pointing_Model, Take_Darks, Take_Flats);

  subtype Setup_Command_No_Fucuser is Setup_Command range Build_Pointing_Model .. Setup_Command'last;

  procedure Show (Visible_In : Duration);

  procedure Show (Information : Telescope.Data);

  procedure Show (The_Target : Name.Id);

  procedure Go_To (The_Target : Name.Id);

  procedure Clear_Target;

  procedure Execute (The_Startup_Handler     : not null access procedure;
                     The_Action_Handler      : Action_Handler;
                     The_Termination_Handler : not null access procedure);

  procedure Perform_Goto;

  procedure Perform_Stop;

  procedure Clear_Targets;

  procedure Define (New_Targets : Name.Id_List_Access);

  procedure Update_Targets;
  -- PRECONDITION: Targets defined

  function Window_Minimized return Boolean;

  function In_Setup_Mode return Boolean;

  function Target_Name return String;

  procedure Show_Description (Image : String);

  procedure Show_Error (Message : String := Error.Message);

private

  package Log is new Traces ("User");

end User;
