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
with Gui.Radio_Menu_Of;
with Lexicon;
with Name.Catalog;
with Targets.Filter;
with Text;
with User.Control;

package body User.CDK is

  The_Status : Telescope.State := Telescope.Unknown;

  subtype M3_Position  is Telescope.M3_Position;
  use all type M3_Position;

  The_M3_Position : M3_Position := Unknown;

  Action_Routine   : Action_Handler;
  The_Last_Action  : Action := Action'pred (Button_Action'first);
  Last_Action_Time : Ada.Real_Time.Time := Ada.Real_Time.Time_First;

  New_Model_Point : Boolean := False;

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
    New_Model_Point := True;
    Signal_Action (Go_To);
  end Signal_Goto;


  procedure Signal_Auto_Focus is
  begin
    Signal_Action (Auto_Focus);
  end Signal_Auto_Focus;


  procedure Signal_Add_Model_Point is
  begin
    Signal_Action (Add_Model_Point);
    New_Model_Point := False;
  end Signal_Add_Model_Point;


  procedure Signal_Stop is
  begin
    Signal_Action (Stop);
  end Signal_Stop;


  procedure Signal_Shutdown is
  begin
    Signal_Action (Shutdown);
  end Signal_Shutdown;


  type Option_Group is (Ocular, Camera);

  package Option_Menu is new Gui.Radio_Menu_Of (Option_Group);


  type Ocular_Option is (Normal, Customer_Wow_Experience);

  function Image_Of (The_Option : Ocular_Option) return String is
  begin
    case The_Option is
    when Normal =>
      return "Normal";
    when Customer_Wow_Experience =>
      return "CWE";
    end case;
  end Image_Of;


  type Camera_Option is (Normal, Auto_Focus, Add_Model_Point);

  function Image_Of (The_Option : Camera_Option) return String is
  begin
    return Text.Legible_Of (The_Option'image);
  end Image_Of;


  function Option_Images return Option_Menu.Images is
    Ocular_Option_Images : Text.List;
    Camera_Option_Images : Text.List;
  begin
    for Element in Ocular_Option loop
      Ocular_Option_Images.Append (Image_Of (Element));
    end loop;
    for Element in Camera_Option loop
      Camera_Option_Images.Append (Image_Of (Element));
    end loop;
    return [Ocular => Ocular_Option_Images.To_Vector,
            Camera => Camera_Option_Images.To_Vector];
  end Option_Images;


  Last_Camera_Option : Camera_Option := Camera_Option'last;
  The_Camera_Option  : Camera_Option := Normal;

  procedure Option_Handler (The_Group  : Option_Group;
                            The_Option : String) is
  begin
    Log.Write ("Group  : " & The_Group'image);
    Log.Write ("Option : " & The_Option);
    case The_Group is
    when Ocular =>
      Cwe.Set (To => (if The_Option = "CWE" then Cwe.On else Cwe.Off));
      The_Camera_Option := Normal;
    when Camera =>
      The_Camera_Option := Camera_Option'value(Text.Identifier_Of (The_Option));
      New_Model_Point := True;
      Cwe.Set (Cwe.Off);
    end case;
  exception
  when others =>
    Log.Error ("Option_Handler");
  end Option_Handler;


  procedure Handle_Camera_Commands is
  begin
    case The_M3_Position is
    when Camera =>
      Option_Menu.Set (Camera);
    when others =>
      Option_Menu.Set (Ocular);
    end case;
  end Handle_Camera_Commands;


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
        Control.Define_Buttons (Disable, Disable);
      when Telescope.Disconnected =>
        Control.Define_Buttons (Startup, Disable);
      when Telescope.Connected | Telescope.Enabled =>
        Control.Define_Buttons (Startup, Park_Or_Shutdown);
      when Telescope.Disconnecting | Telescope.Disabling | Telescope.Parking =>
        Control.Define_Buttons (Disable, Stop);
      when Telescope.Connecting | Telescope.Enabling | Telescope.Homing =>
        Control.Define_Buttons (Disable, Stop);
      when Telescope.Stopped =>
        Control.Define_Buttons (Go_To, Park_Or_Shutdown);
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
          case The_Camera_Option is
          when Normal =>
            Control.Define_Buttons (Go_To, Stop);
          when Auto_Focus =>
            Control.Define_Buttons (Auto_Focus, Stop);
          when Add_Model_Point =>
            if New_Model_Point then
              Control.Define_Buttons (Model_Point, Stop);
            else
              Control.Define_Buttons (Go_To, Stop);
            end if;
          end case;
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

  begin -- Show
    if Information.M3.Position /= The_M3_Position then
      The_M3_Position := Information.M3.Position;
      Handle_Camera_Commands;
    end if;
    if (The_Status /= Information.Status) or
       (Last_Target_Defined /= Control.Target_Defined) or
       (Last_Camera_Option /= The_Camera_Option)
    then
      The_Status := Information.Status;
      Last_Target_Defined := Control.Target_Defined;
      Last_Camera_Option := The_Camera_Option;
      Define_Control_Buttons;
    end if;
    User.Control.Show (Information.Moving_Speed);
    Gui.Set_Status_Line (Information.Status'img);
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
      Dummy_Page : Gui.Page;
    begin
      Name.Catalog.Create_Menu (Define_Catalog_Signal'access);
      Targets.Filter.Create_Menu (Update_Signal'access);
      Option_Menu.Create (Lexicon.Image_Of (Lexicon.Option), Option_Images, Option_Handler'access);
      Control.Define_Page (Gui.Create (Dummy_Page, "Control"), Show_Progress => True);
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
