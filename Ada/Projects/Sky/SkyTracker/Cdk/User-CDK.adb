-- *********************************************************************************************************************
-- *                       (c) 2023 .. 2026 by White Elephant GmbH, Schaffhausen, Switzerland                          *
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
with Cwe;
with PWI4;
with Lexicon;
with Name.Catalog;
with Options;
with Picture;
with Targets.Filter;
with User.Control;
with User.Viewer;
with Units;

package body User.CDK is

  Control_Page : Gui.Page;
  Image_Page   : Gui.Page;

  Max_Rotation : constant Control.Degrees := 90.0;

  The_Status : Telescope.State := Telescope.Unknown;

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


  procedure Signal_Startup is
  begin
    Signal_Action (Startup);
  end Signal_Startup;


  procedure Signal_Goto is
  begin
    Cwe.New_Offset;
    Signal_Action (Go_To);
  end Signal_Goto;


  procedure Signal_Auto_Focus is
  begin
    Signal_Action (Auto_Focus);
  end Signal_Auto_Focus;


  procedure Signal_Stop is
  begin
    Signal_Action (Stop);
  end Signal_Stop;


  procedure Signal_Shutdown is
  begin
    Signal_Action (Shutdown);
  end Signal_Shutdown;


  procedure Show (Information : Telescope.Data) is

    procedure Define_Control_Buttons is

      use all type Control.Left_Button;
      use all type Control.Right_Button;

      function Park_Or_Shutdown return Control.Right_Button is
      begin
        if Telescope.Park_Position_Defined then
          return Park;
        else
          return Shutdown;
        end if;
      end Park_Or_Shutdown;

    begin -- Define_Control_Buttons
      case The_Status is
      when Telescope.Unknown | Telescope.Mount_Error =>
        Control.Disable_Handbox;
        Control.Define_Buttons (Disable, Disable);
      when Telescope.Disconnected =>
        Control.Disable_Handbox;
        Control.Define_Buttons (Startup, Disable);
      when Telescope.Connected | Telescope.Enabled =>
        Control.Define_Buttons (Startup, Park_Or_Shutdown);
      when Telescope.Disconnecting | Telescope.Disabling | Telescope.Parking =>
        Control.Disable_Handbox;
        Control.Define_Buttons (Disable, Stop);
      when Telescope.Connecting | Telescope.Enabling | Telescope.Homing =>
        Control.Define_Buttons (Disable, Stop);
      when Telescope.Stopped =>
        Control.Define_Buttons (Go_To, Park_Or_Shutdown);
        Control.Enable_Handbox;
      when Telescope.Positioned | Telescope.Waiting =>
        Control.Define_Buttons (Go_To, Stop);
      when Telescope.Positioning | Telescope.Preparing | Telescope.Approaching | Telescope.Following =>
        if Information.Target_Is_Sun then
          Control.Define_Buttons (Go_To, Park_Or_Shutdown);
        else
          Control.Define_Buttons (Go_To, Stop);
        end if;
      when Telescope.Tracking =>
        if Information.Target_Is_Sun then
          Control.Define_Buttons (Go_To, Park_Or_Shutdown);
        else
          Control.Define_Buttons (Go_To, Stop);
        end if;
      when Telescope.Capturing =>
        Control.Define_Buttons (Disable, Stop);
      when Telescope.Solving | Telescope.Focusing =>
        Control.Define_Buttons (Disable, Stop);
      when Telescope.Stopping =>
        Control.Define_Buttons (Disable, Disable);
      end case;
    end Define_Control_Buttons;

    use type Telescope.State;
    use type PWI4.Degrees;

    Normal_Position : constant PWI4.Degrees := Telescope.Rotator_Normal_Position;

  begin -- Show
    if (The_Status /= Information.Status) or
       (Last_Target_Defined /= Control.Target_Defined)
    then
      The_Status := Information.Status;
      Last_Target_Defined := Control.Target_Defined;
      Define_Control_Buttons;
    end if;
    Control.Show (Information.Moving_Speed);
    Control.Show (Information.M3.Position);
    Control.Show (Exists   => Information.Focuser.Exists,
                  Position => Information.Focuser.Position,
                  Moving   => Information.Focuser.Moving,
                  Enabled  => Information.Status in Telescope.Is_Tracking);
    Control.Show (Exists   => Information.Focuser.Exists,
                  Position => User.Control.Degrees(Information.Rotator.Mech_Position - Normal_Position),
                  Slewing  => Information.Rotator.Slewing,
                  Enabled  => Information.Status in Telescope.Stopped | Telescope.Is_Tracking);
    Gui.Set_Status_Line (Information.Status'img);
    if Image_Page_Selected then
      Viewer.Update (Acquisition_Enabled => Information.Status in Telescope.Stopped | Telescope.Is_Tracking);
    end if;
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
  end Enter_Control_Page;


  procedure Enter_Image_Page is
  begin
    Image_Page_Selected := True;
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
      use type User.Control.Degrees;
    begin
      Name.Catalog.Create_Menu (Define_Catalog_Signal'access);
      Targets.Filter.Create_Menu (Update_Signal'access);
      Options.Create_Menu;
      Control.Define (Gui.Create (Control_Page,
                                  Lexicon.Image_Of (Lexicon.Control),
                                  Enter_Control_Page'unrestricted_access), Units.Cdk);
      Control.Define (Telescope.Focuser_Goto'access,
                      Telescope.Focuser_Min_Position,
                      Telescope.Focuser_Max_Position);
      Control.Define (Telescope.Rotator_Goto'access,
                      Min_Angle => -Max_Rotation,
                      Max_Angle => Max_Rotation);
      if Picture.Processing_Enabled then
        Viewer.Define (Gui.Create (Image_Page,
                                   Lexicon.Image_Of (Lexicon.Image),
                                   Enter_Image_Page'unrestricted_access));
        Picture.Start_Receiving (Viewer.Show_Picture'access);
      end if;
      The_Startup_Handler.all;
    exception
    when Item: others =>
      Log.Termination (Item);
    end Create_Interface;


    procedure Termination is
    begin
      Picture.Stop_Receiving;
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
    Log.Write ("Teminated");
  end Execute;

end User.CDK;
