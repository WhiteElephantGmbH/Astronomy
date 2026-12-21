-- *********************************************************************************************************************
-- *                          (c) 2026 by White Elephant GmbH, Schaffhausen, Switzerland                             *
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

with Targets;
with Text;
with User.CDK;
with User.Control;

package body User is

  procedure Show_Description (Image : String) renames Control.Set_Description;

  procedure Show (Visible_In : Duration) is
  begin
    Show_Description (Targets.Text_Of (Visible_In));
  end Show;


  procedure Show_Error (Message : String := Error.Message) is
  begin
    Log.Warning ("Error: " & Message);
    Gui.Message_Box (Message);
    Gui.Beep;
  end Show_Error;


  procedure Show (The_Target : Name.Id) renames CDK.Show_Target;

  procedure Go_To (The_Target : Name.Id) renames CDK.Goto_Target;

  function Target_Name return String is (Control.Target_Image);

  procedure Clear_Target is
  begin
    Control.Set_Target ("");
  end Clear_Target;


  procedure Clear_Targets renames Control.Clear_All_Targets;

  procedure Define (New_Targets : Name.Id_List_Access) renames Control.Define_New;

  procedure Update_Targets renames Control.Update_Target_List;


  procedure No_Operation is
  begin
    null;
  end No_Operation;


  function Image_Of (Item         : String;
                     No_Value_For : String := "") return String is
    Image : constant String := Text.Trimmed (Item);
  begin
    if Image = No_Value_For then
      return "";
    end if;
    return Image;
  end Image_Of;


  procedure Disable (The_Button : Gui.Button) is
  begin
    Gui.Set_Text (The_Button, "");
    Gui.Disable (The_Button);
  end Disable;


  procedure Enable (The_Button : Gui.Button;
                    The_Text   : String) is
  begin
    Gui.Set_Text (The_Button, The_Text);
    Gui.Enable (The_Button);
  end Enable;


  procedure Perform_Define_Target renames CDK.Signal_Define_Target;

  procedure Perform_Unpark renames No_Operation;

  procedure Perform_Startup renames CDK.Signal_Startup;

  procedure Perform_Goto renames CDK.Signal_Goto;

  procedure Perform_View renames No_Operation;

  procedure Perform_Auto_Focus renames CDK.Signal_Auto_Focus;

  procedure Perform_Stop renames CDK.Signal_Stop;

  procedure Perform_Take_Flats renames No_Operation;

  procedure Perform_Take_Darks renames No_Operation;

  procedure Perform_End_Taking renames No_Operation;

  procedure Perform_Park renames CDK.Signal_Shutdown; -- parking on the way to shutdown

  procedure Perform_Shutdown renames CDK.Signal_Shutdown;

  function Window_Minimized return Boolean is (Gui.Application_Is_Minimized);

end User;
