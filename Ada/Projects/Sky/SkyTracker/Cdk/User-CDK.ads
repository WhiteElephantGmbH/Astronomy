-- *********************************************************************************************************************
-- *                       (c) 2019 .. 2026 by White Elephant GmbH, Schaffhausen, Switzerland                          *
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

package User.CDK is

  type Action is (Define_Catalog, Define_Target,
                  Startup, Shutdown, Stop, Go_To, Auto_Focus, Add_Model_Point, -- Button_Action
                  Update, Close);

  subtype Button_Action is Action range Startup .. Add_Model_Point;

  type Action_Handler is access procedure (The_Action : Action);

  procedure Show (Information : Telescope.Data);

  procedure Show_Target (Id : Name.Id);

  procedure Goto_Target (Id : Name.Id);

  procedure Execute (The_Startup_Handler     : not null access procedure;
                     The_Action_Handler      : Action_Handler;
                     The_Termination_Handler : not null access procedure);

  procedure Signal_Define_Target;

  procedure Signal_Startup;

  procedure Signal_Goto;

  procedure Signal_Auto_Focus;

  procedure Signal_Add_Model_Point;

  procedure Signal_Stop;

  procedure Signal_Shutdown;

end User.CDK;
