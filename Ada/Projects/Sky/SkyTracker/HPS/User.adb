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

with Ada.Real_Time;
with Application;
with Name.Catalog;
with Targets.Filter;
with Ten_Micron;
with Text;
with User.Control;
with User.Display;
with User.Setup;

package body User is

  Control_Page : Gui.Page;
  Display_Page : Gui.Page;
  Setup_Page   : Gui.Page;

  type Page is (Is_Control, Is_Display, Is_Setup);

  Is_Expert_Mode : Boolean := False;

  The_Page : Page := Is_Control;

  Action_Routine   : Action_Handler;
  The_Last_Action  : Action := Action'pred (Button_Action'first);
  Last_Action_Time : Ada.Real_Time.Time := Ada.Real_Time.Time_First;


  procedure Signal_Action (The_Action : Action) is
    Now : constant Ada.Real_Time.Time := Ada.Real_Time.Clock;
    use type Ada.Real_Time.Time;
  begin
    if Action_Routine /= null then
      if The_Action in Button_Action and The_Last_Action = The_Action then
        if Now < Last_Action_Time + Ada.Real_Time.Milliseconds (500) then
          Log.Write ("Double Click on " & The_Action'img);
          return;
        end if;
      end if;
      Log.Write ("Signal: " & The_Action'img);
      Action_Routine.all (The_Action);
      Last_Action_Time := Now;
      The_Last_Action := The_Action;
    end if;
  end Signal_Action;


  procedure Perform_Park is
  begin
    Clear_Target;
    Signal_Action (Park);
  end Perform_Park;


  procedure Perform_Unpark is
  begin
    Clear_Target;
    Signal_Action (Unpark);
  end Perform_Unpark;


  procedure Perform_Stop is
  begin
    Setup_Command_Is_Active := False;
    Signal_Action (Stop);
  end Perform_Stop;


  procedure Perform_Goto is
  begin
    Signal_Action (Go_To);
  end Perform_Goto;


  procedure No_Operation is
  begin
    null;
  end No_Operation;


  procedure Show (Visible_In : Duration) is
  begin
    Show_Description (Targets.Text_Of (Visible_In));
  end Show;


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


  procedure Show (Information : Telescope.Data) is
  begin
    if (The_Status /= Information.Status)
      or (The_Mode /= Information.Mode)
      or (Processing_Is_Enabled /= Information.Processing_Enabled)
      or (Last_Target_Selection /= The_Target_Selection)
      or Align_Change
      or Setup_Command_Change
    then
      Align_Change := False;
      Setup_Command_Change := False;
      The_Status := Information.Status;
      The_Mode := Information.Mode;
      Processing_Is_Enabled := Information.Processing_Enabled;
      Target_Is_Sun := Information.Target_Is_Sun;
      Last_Target_Selection := The_Target_Selection;
      Control.Define_Buttons;
      if Is_Expert_Mode then
        Setup.Define_Buttons;
      end if;
      Gui.Set_Status_Line (Information.Status'img & (
                           if The_Mode = Normal then "" else " [" & Text.Legible_Of (The_Mode'image) & ']'));
    end if;
    case The_Page is
    when Is_Control =>
      null;
    when Is_Display =>
      User.Display.Show (Information.To_Display);
    when Is_Setup =>
      User.Setup.Show (Information.To_Setup);
    end case;
  end Show;


  procedure Show (The_Target : Name.Id) is
  begin
    if Name.Exists (The_Target) then
      Control.Set_Target (Name.Image_Of (The_Target));
      Signal_Action (Define_Target);
    end if;
  end Show;


  procedure Go_To (The_Target : Name.Id) is
  begin
    Show (The_Target);
    Perform_Goto;
  end Go_To;


  procedure Clear_Target is
  begin
    Control.Set_Target ("");
  end Clear_Target;


  function Target_Name return String is (Control.Target_Image);

  procedure Show_Description (Image : String) renames Control.Set_Description;


  procedure Show_Error (Message : String := Error.Message) is
  begin
    Log.Warning ("Error: " & Message);
    Gui.Message_Box (Message);
    Gui.Beep;
  end Show_Error;


  procedure Enter_Control_Page is
  begin
    The_Page := Is_Control;
  end Enter_Control_Page;


  procedure Enter_Display_Page is
  begin
    The_Page := Is_Display;
  end Enter_Display_Page;


  procedure Enter_Setup_Page is
  begin
    The_Page := Is_Setup;
  end Enter_Setup_Page;


  procedure Define_Signal is
  begin
    Signal_Action (Define_Catalog);
  end Define_Signal;


  procedure Update_Signal is
  begin
    Signal_Action (Update);
  end Update_Signal;


  Astronomy_Item : Gui.Checked_Menu_Item;


  procedure Change_Color_Mode (Unused_Item : Gui.Information) is
    pragma Unreferenced (Unused_Item);
  begin
    Gui.Set_Color_Mode (if Gui.Is_Set (Astronomy_Item) then Gui.Astronomy else Gui.Normal);
  end Change_Color_Mode;


  procedure Create_Options_Menu is
    use type Gui.Color_Mode;
    Options : constant Gui.Menu := Gui.Add_Menu ("Options");
  begin
    Astronomy_Item := Gui.Add_Menu_Item ("Astronomy Mode", Options, Change_Color_Mode'access);
    if Gui.Get_Color_Mode = Gui.Astronomy then
      Gui.Set (Astronomy_Item);
    end if;
  end Create_Options_Menu;


  procedure Execute (The_Startup_Handler     : not null access procedure;
                     The_Action_Handler      : Action_Handler;
                     The_Termination_Handler : not null access procedure) is

    Windows_Width  : constant Natural := 260;
    Windows_Height : constant Natural := 800;

    procedure Create_Interface is

    begin -- Create_Interface
      Name.Catalog.Create_Menu (Define_Signal'access);
      Targets.Filter.Create_Menu (Update_Signal'access);
      Create_Options_Menu;
      Control.Define_Page (Gui.Create (Control_Page, "Control", Enter_Control_Page'access));
      Is_Expert_Mode := Ten_Micron.Is_Expert_Mode;
      if Is_Expert_Mode then
        Display.Define_Page (Gui.Create (Display_Page, "Display", Enter_Display_Page'access));
        Setup.Define_Page (Gui.Create (Setup_Page, "Setup", Enter_Setup_Page'access));
      end if;
      The_Startup_Handler.all;
    exception
    when Item: others =>
      Log.Termination (Item);
    end Create_Interface;


    procedure Termination is
    begin
      Signal_Action (Close);
      Log.Write ("Terminating");
      The_Termination_Handler.all;
    exception
    when others =>
      Log.Error ("Termination failed");
    end Termination;

  begin -- Execute
    Action_Routine := The_Action_Handler;
    Gui.Execute (Application_Name    => Application.Title,
                 Startup_Routine     => Create_Interface'access,
                 Termination_Routine => Termination'access,
                 Initial_Metrics     => (Width  => Windows_Width,
                                         Height => Windows_Height,
                                         others => <>));
    Log.Write ("Teminated");
  end Execute;


  procedure Clear_Targets renames Control.Clear_All_Targets;

  procedure Define (New_Targets : Name.Id_List_Access) renames Control.Define_New;

  procedure Update_Targets renames Control.Update_Target_List;

  function Window_Minimized return Boolean is (Gui.Application_Is_Minimized);


  function In_Setup_Mode return Boolean is
  begin
    case The_Page is
    when Is_Setup =>
      return True;
    when others =>
      return False;
    end case;
  end In_Setup_Mode;

end User;
