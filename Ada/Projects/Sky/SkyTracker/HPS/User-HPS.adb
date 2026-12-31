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

with Acquisition;
with Ada.Real_Time;
with Alignment;
with Application;
with Lexicon;
with Name.Catalog;
with Options;
with Receiver;
with Targets.Filter;
with Ten_Micron;
with Text;
with User.Control;
with User.HPS.Display;
with User.HPS.Focuser;
with User.HPS.Setup;
with User.Viewer;
with Units;

package body User.HPS is

  Control_Page  : Gui.Page;
  Control_Group : Gui.Group;
  Image_Page    : Gui.Page;
  Display_Page  : Gui.Page;
  Setup_Page    : Gui.Page;

  type Page is (Is_Control, Is_Image, Is_Display, Is_Setup);

  Is_Expert_Mode : Boolean := False;

  subtype State is Telescope.State;
  subtype Error_State   is Telescope.Error_State;
  subtype Transit_State is Telescope.Transit_State;

  use all type State;

  The_Status : State := Disconnected;

  use all type Telescope.Operation_Mode;

  The_Mode : Telescope.Operation_Mode := Normal;

  Processing_Is_Enabled : Boolean := False;

  function Processing_Enabled return Boolean is (Processing_Is_Enabled);


  Setup_Command_Change : Boolean := False;

  procedure Set_New_Setup_Command is
  begin
    Setup_Command_Change := True;
  end Set_New_Setup_Command;


  The_Page : Page := Is_Control;

  Action_Routine   : Action_Handler;
  The_Last_Action  : Action := Action'pred (Button_Action'first);
  Last_Action_Time : Ada.Real_Time.Time := Ada.Real_Time.Time_First;

  Last_Target_Defined : Boolean := not Control.Target_Defined;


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


  procedure Signal_Define_Target is
  begin
    Signal_Action (Define_Target);
  end Signal_Define_Target;


  procedure Signal_Park is
  begin
    Clear_Target;
    Signal_Action (Park);
  end Signal_Park;


  procedure Signal_Unpark is
  begin
    Clear_Target;
    Signal_Action (Unpark);
  end Signal_Unpark;


  procedure Signal_Stop is
  begin
    Setup_Command_Is_Active := False;
    Signal_Action (Stop);
  end Signal_Stop;


  procedure Signal_Take_Flats is
  begin
    Signal_Action (Take_Flats);
  end Signal_Take_Flats;


  procedure Signal_Take_Darks is
  begin
    Signal_Action (Take_Darks);
  end Signal_Take_Darks;


  procedure Signal_End_Taking is
  begin
    Signal_Action (End_Taking);
  end Signal_End_Taking;


  procedure Signal_Goto is
  begin
    Signal_Action (Go_To);
  end Signal_Goto;


  procedure Signal_View is
  begin
    Signal_Action (View);
  end Signal_View;


  procedure Show (Information : Telescope.Data) is

    Is_Taking : constant Boolean := Information.Mode in Telescope.Taking_Operation;

    procedure Define_Control_Buttons is
      use all type Control.Left_Button;
      use all type Control.Right_Button;
    begin
      case The_Status is
      when Disconnected | Error_State | Inhibited | Unparking =>
        Control.Define_Buttons (Disable, Disable);
        Control.Disable_Handbox;
      when Parked =>
        Control.Define_Buttons (Disable, Unpark);
        Control.Disable_Handbox;
      when Slewing =>
        if Is_Taking then
          Control.Define_Buttons (Go_To, End_Taking);
        else
          Control.Define_Buttons (Go_To, Stop);
        end if;
      when Parking | Homing | Following | Transit_State | Positioned =>
        Control.Define_Buttons (Go_To, Stop);
      when Stopped | Outside =>
        Control.Define_Buttons (Go_To, Park);
        Control.Enable_Handbox;
      when Tracking =>
        Control.Enable_Handbox;
        if Is_Taking then
          Control.Define_Buttons (Go_To, End_Taking);
        elsif The_Mode = Normal and then Processing_Enabled then
          Control.Define_Buttons (View, Stop);
        else
          Control.Define_Buttons (Go_To, Stop);
        end if;
      when Capturing | Solving =>
        Control.Disable_Handbox;
        if Is_Taking then
          Control.Define_Buttons (Go_To, End_Taking);
        else
          Control.Define_Buttons (Disable, Stop);
        end if;
      when Focusing =>
        Control.Disable_Handbox;
        Control.Define_Buttons (Disable, Stop);
      end case;
    end Define_Control_Buttons;

    procedure Define_Setup_Buttons is
      use all type Setup.Left_Button;
      use all type Setup.Right_Button;
    begin
      case The_Status is
      when Disconnected | Error_State | Inhibited | Unparking =>
        Setup.Define_Buttons (Disable, Disable);
      when Parked =>
        Setup.Define_Buttons (Disable, Unpark);
      when Parking | Homing | Following | Transit_State | Positioned =>
        Setup.Define_Buttons (Disable, Stop);
      when Stopped | Outside =>
        if Information.To_Setup.Align_Points > 3 and Alignment.Ready then
          Setup.Define_Buttons (Align, Clear);
        else
          Setup.Define_Buttons (Disable, Park);
        end if;
      when Tracking =>
        if Is_Taking then
          Setup.Define_Buttons (Disable, Stop);
        else
          Setup.Define_Buttons (Commands, Stop);
        end if;
      when Capturing | Focusing | Slewing | Solving =>
        Setup.Define_Buttons (Disable, Stop);
      end case;
    end Define_Setup_Buttons;

  begin -- Show
    if (The_Status /= Information.Status)
      or (The_Mode /= Information.Mode)
      or (Processing_Is_Enabled /= Information.Processing_Enabled)
      or (Last_Target_Defined /= Control.Target_Defined)
      or Setup_Command_Change
    then
      Setup_Command_Change := False;
      The_Status := Information.Status;
      The_Mode := Information.Mode;
      Processing_Is_Enabled := Information.Processing_Enabled;
      Last_Target_Defined := Control.Target_Defined;
      Define_Control_Buttons;
      if Is_Expert_Mode then
       Define_Setup_Buttons;
      end if;
      Gui.Set_Status_Line (Information.Status'img & (
                           if The_Mode = Normal then "" else " [" & Text.Legible_Of (The_Mode'image) & ']'));
    end if;
    case The_Page is
    when Is_Control =>
      Focuser.Show;
      User.Control.Show (Information.To_Display.Moving_Speed);
      if Information.Has_Time_Control then
        User.Control.Show (Information.To_Display.Time_Delta);
      else
        User.Control.Hide_Time_Offset;
      end if;
    when Is_Display =>
      User.HPS.Display.Show (Information.To_Display);
    when Is_Setup =>
      User.HPS.Setup.Show (Information.To_Setup);
    when Is_Image =>
      declare
        Is_Ready : constant Boolean := The_Status = Tracking and then The_Mode = Normal;
      begin
        Viewer.Update (Acquisition_Enabled => Is_Ready and then Information.Parameters_Enabled,
                       Taking_Enabled      => Is_Ready and then Information.Parameters_Enabled,
                       Active_Operation    => (case The_Mode is
                                               when Taking_Flats => Viewer.Taking_Flats,
                                               when Taking_Darks => Viewer.Taking_Darks,
                                               when Acquiring    => Viewer.Viewing,
                                               when others       => Viewer.Disabled));
      end;
    end case;
  end Show;


  procedure Show_Target (Id : Name.Id) is
  begin
    if Name.Exists (Id) then
      Control.Set_Target (Name.Image_Of (Id));
      Signal_Action (Define_Target);
    end if;
  end Show_Target;


  procedure Goto_Target (Id : Name.Id) is
  begin
    Show (Id);
    Perform_Goto;
  end Goto_Target;


  procedure Enter_Control_Page is
  begin
    Image_Page_Selected := False;
    The_Page := Is_Control;
  end Enter_Control_Page;


  procedure Enter_Display_Page is
  begin
    Image_Page_Selected := False;
    The_Page := Is_Display;
  end Enter_Display_Page;


  procedure Enter_Setup_Page is
  begin
    Image_Page_Selected := False;
    The_Page := Is_Setup;
  end Enter_Setup_Page;


  procedure Enter_Image_Page is
  begin
    Viewer.Refresh_Calibration;
    Image_Page_Selected := True;
    The_Page := Is_Image;
  end Enter_Image_Page;


  procedure Define_Catalog_Signal is
  begin
    Signal_Action (Define_Catalog);
  end Define_Catalog_Signal;


  procedure Update_Signal is
  begin
    Signal_Action (Update);
  end Update_Signal;


  procedure Execute (The_Startup_Handler     : not null access procedure;
                     The_Action_Handler      : Action_Handler;
                     The_Termination_Handler : not null access procedure) is

    procedure Create_Interface is
    begin
      Name.Catalog.Create_Menu (Define_Catalog_Signal'access);
      Targets.Filter.Create_Menu (Update_Signal'access);
      Options.Create_Menu;
      Control_Group := Gui.Create (Control_Page, Lexicon.Image_Of (Lexicon.Control), Enter_Control_Page'access);
      Focuser.Define (Control_Group);
      Control.Define (Control_Group, Units.Hps);
      if Acquisition.Enabled then
        Viewer.Define (Gui.Create (Image_Page, Lexicon.Image_Of (Lexicon.Image), Enter_Image_Page'access));
        Receiver.Start (Viewer.Show_Picture'access);
      end if;
      Is_Expert_Mode := Ten_Micron.Is_Expert_Mode;
      if Is_Expert_Mode then
        Display.Define (Gui.Create (Display_Page, "Display", Enter_Display_Page'access));
        Setup.Define (Gui.Create (Setup_Page, "Setup", Enter_Setup_Page'access));
      end if;
      The_Startup_Handler.all;
    exception
    when Item: others =>
      Log.Termination (Item);
    end Create_Interface;


    procedure Termination is
    begin
      Receiver.Close;
      Signal_Action (Close);
      Log.Write ("Terminating");
      The_Termination_Handler.all;
    exception
    when others =>
      Log.Error ("Termination failed");
    end Termination;

    Windows_Width  : constant := 300;
    Windows_Height : constant := 800;

  begin -- Execute
    Action_Routine := The_Action_Handler;
    Gui.Execute (Application_Name    => Application.Title,
                 Startup_Routine     => Create_Interface'access,
                 Termination_Routine => Termination'access,
                 Initial_Metrics     => (Width  => Windows_Width,
                                         Height => Windows_Height,
                                         others => <>));
    Log.Write ("Terminated");
  end Execute;


  function In_Setup_Mode return Boolean is
  begin
    case The_Page is
    when Is_Setup =>
      return True;
    when others =>
      return False;
    end case;
  end In_Setup_Mode;

end User.HPS;
