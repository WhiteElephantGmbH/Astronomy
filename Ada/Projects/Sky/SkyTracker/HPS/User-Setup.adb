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

with Alignment;
with Camera;
with Earth;
with Focus;
with Focuser_Client;
with Space;
with Text;

package body User.Setup is

  Command_Label : constant String := "Command";

  Setup_Action_Button  : Gui.Button;
  Setup_Control_Button : Gui.Button;
  Setup_Command_Box    : Gui.Plain_Combo_Box;
  Picture_Ra           : Gui.Plain_Edit_Box;
  Picture_Dec          : Gui.Plain_Edit_Box;
  Align_Points         : Gui.Plain_Edit_Box;
  Az_Pole_Box          : Gui.Plain_Edit_Box;
  Alt_Pole_Box         : Gui.Plain_Edit_Box;
  Pole_Error_Box       : Gui.Plain_Edit_Box;
  Pole_Angle_Box       : Gui.Plain_Edit_Box;
  Ortho_Error_Box      : Gui.Plain_Edit_Box;
  Az_Knob_Left_Box     : Gui.Plain_Edit_Box;
  Alt_Knob_Down_Box    : Gui.Plain_Edit_Box;
  Modeling_Terms_Box   : Gui.Plain_Edit_Box;
  Rms_Error_Box        : Gui.Plain_Edit_Box;

  Camera_Model_Box : Gui.Plain_Edit_Box;
  Camera_State_Box : Gui.Plain_Edit_Box;

  Focuser_Model_Box  : Gui.Plain_Edit_Box;
  Focus_State_Box    : Gui.Plain_Edit_Box;
  Half_Flux_Box      : Gui.Plain_Edit_Box;
  Focus_HFD_Box      : Gui.Plain_Edit_Box;
  Focus_Position_Box : Gui.Plain_Edit_Box;

  The_Setup_Command : Setup_Command;

  The_Alignment_Points : Natural := 0;
  Alignment_Is_Ready   : Boolean := False;

  Is_Focusing : Boolean := False;

  Perform_Setup_Action  : Procedure_Access := No_Operation'access;
  Perform_Setup_Control : Procedure_Access := No_Operation'access;


  procedure Perform_Align is
  begin
    Signal_Action (Align);
    Setup_Command_Is_Active := False;
  end Perform_Align;


  procedure Perform_Clear is
  begin
    Setup_Command_Is_Active := False;
    Alignment.Clear;
  end Perform_Clear;


  procedure Perform_Setup_Command is
  begin
    Setup_Command_Is_Active := True;
    Log.Write ("Setup Command - " & Text.Legible_Of (The_Setup_Command'image));
    case The_Setup_Command is
    when Auto_Focus =>
      Signal_Action (Auto_Focus_Start);
      Is_Focusing := True;
    when Build_Pointing_Model =>
      Signal_Action (Start_New_Model);
      Is_Focusing := False;
    when Take_Darks =>
      Signal_Action (Take_Darks);
      Is_Focusing := False;
    when Take_Flats =>
      Signal_Action (Take_Flats);
      Is_Focusing := False;
    end case;
  exception
  when Occurrance: others =>
    Log.Termination (Occurrance);
  end Perform_Setup_Command;


  procedure Define_Buttons is

    procedure Disable_Action is
    begin
      Disable (Setup_Action_Button);
      Perform_Setup_Action := No_Operation'access;
    end Disable_Action;

    procedure Disable_Control is
    begin
      Disable (Setup_Control_Button);
      Perform_Setup_Control := No_Operation'access;
    end Disable_Control;

    procedure Enable_Action (The_Text   : String;
                             The_Action : Procedure_Access) is
    begin
      Enable (Setup_Action_Button, The_Text);
      Perform_Setup_Action := The_Action;
    end Enable_Action;

    procedure Enable_Control (The_Text    : String;
                              The_Control : Procedure_Access) is
    begin
      Enable (Setup_Control_Button, The_Text);
      Perform_Setup_Control := The_Control;
    end Enable_Control;

    procedure Enable_Command is
    begin
      Enable_Action ("Do", Perform_Setup_Command'access);
    end Enable_Command;

    procedure Enable_Stop is
    begin
      Enable_Control ("Stop", Perform_Stop'access);
    end Enable_Stop;

  begin -- Define_Setup_Buttons
    case The_Status is
    when Disconnected | Error_State | Inhibited | Unparking =>
      Disable_Action;
      Disable_Control;
    when Parked =>
      Disable_Action;
      Enable_Control ("Unpark", Perform_Unpark'access);
    when Parking | Homing | Following | Transit_State | Positioned =>
      Disable_Action;
      Enable_Stop;
    when Stopped | Outside =>
      if Alignment.Ready then
        Enable_Action ("Align", Perform_Align'access);
      else
        case The_Setup_Command is
        when Auto_Focus =>
          Disable_Action;
        when Build_Pointing_Model =>
          Enable_Command;
        when Take_Darks | Take_Flats =>
          Disable_Action;
        end case;
      end if;
      if Alignment.Star_Count > 0 then
        Enable_Control ("Clear", Perform_Clear'access);
      else
        Enable_Control ("Park", Perform_Park'access);
      end if;
    when Tracking =>
      case The_Setup_Command is
      when Auto_Focus =>
        if not Setup_Command_Is_Active then
          Enable_Command;
        end if;
      when Build_Pointing_Model =>
        Disable_Action;
      when Take_Darks | Take_Flats =>
        if Processing_Is_Enabled then
          Enable_Command;
        else
          Disable_Action;
        end if;
      end case;
      Enable_Stop;
    when Capturing | Focusing | Slewing | Solving =>
      Disable_Action;
      Enable_Stop;
    end case;
  end Define_Buttons;


  procedure Show (Information : Telescope.Setup_Data) is

    procedure Show_Camera_Information is
    begin
      Gui.Set_Text (Camera_Model_Box, Camera.Model_Image);
      Gui.Set_Text (Camera_State_Box, Text.Legible_Of (Camera.Actual_Information.State'image));
    end Show_Camera_Information;


    procedure Show_Focus_Information is
      Focusing_State : constant Focus.Status := Focus.Actual_State;
      Evaluation     : constant Focus.Result := Focus.Evaluation_Result;
    begin
      case Focusing_State is
      when Focus.No_Focuser =>
        Gui.Set_Text (Focuser_Model_Box, "");
        Gui.Set_Text (Focus_State_Box, "");
        Gui.Set_Text (Half_Flux_Box, "");
        Gui.Set_Text (Focus_HFD_Box, "");
        Gui.Set_Text (Focus_Position_Box, "");
      when others =>
        Gui.Set_Text (Focuser_Model_Box, Focus.Focuser_Image);
        Gui.Set_Text (Focus_State_Box, Text.Legible_Of (Focusing_State'image));
        Gui.Set_Text (Half_Flux_Box, Image_Of (Evaluation.Half_Flux'image, No_Value_For => "0"));
        Gui.Set_Text (Focus_HFD_Box, Image_Of (Evaluation.HFD'image, No_Value_For => "0"));
        Gui.Set_Text (Focus_Position_Box, Image_Of (Evaluation.Position'image, No_Value_For => "0"));
      end case;
      case Focusing_State is
      when Focus.No_Focuser | Focus.Undefined | Focus.Focused =>
        if Is_Focusing then
          Is_Focusing := False;
          Setup_Command_Is_Active := False;
        end if;
      when Focus.Starting | Focus.Positioning | Focus.Capturing | Focus.Evaluated | Focus.Failed =>
        null;
      end case;
    end Show_Focus_Information;

  begin -- Show
    if Space.Direction_Is_Known (Information.Picture_Direction) then
      Gui.Set_Text (Picture_Dec, Space.Dec_Image_Of (Information.Picture_Direction));
      Gui.Set_Text (Picture_Ra, Space.Ra_Image_Of (Information.Picture_Direction));
    else
      Gui.Set_Text (Picture_Dec, "");
      Gui.Set_Text (Picture_Ra, "");
    end if;
    Align_Change := The_Alignment_Points /= Information.Align_Points or Alignment.Ready /= Alignment_Is_Ready;
    Alignment_Is_Ready := Alignment.Ready;
    The_Alignment_Points := Information.Align_Points;
    Gui.Set_Text (Align_Points, Image_Of (The_Alignment_Points'image, No_Value_For => "0"));
    declare
      Info : Alignment.Information renames Information.Alignment_Info;
    begin
      if Earth.Direction_Is_Known (Info.Ra_Axis_Direction) then
        Gui.Set_Text (Az_Pole_Box, Earth.Az_Offset_Image_Of (Info.Ra_Axis_Direction));
        Gui.Set_Text (Alt_Pole_Box, Earth.Alt_Offset_Image_Of (Info.Ra_Axis_Direction));
        Gui.Set_Text (Pole_Error_Box, Image_Of (Info.Polar_Align_Error'image));
        Gui.Set_Text (Pole_Angle_Box, Image_Of (Info.Ra_Axis_Angle'image));
        Gui.Set_Text (Ortho_Error_Box, Image_Of (Info.Orthogonality_Error'image, No_Value_For => "0.0000"));
        Gui.Set_Text (Az_Knob_Left_Box, Image_Of (Info.Az_Knob_Turns_Left'image));
        Gui.Set_Text (Alt_Knob_Down_Box, Image_Of (Info.Alt_Knob_Turns_Down'image));
        Gui.Set_Text (Modeling_Terms_Box, Image_Of (Info.Modeling_Terms'image, No_Value_For => "0"));
        Gui.Set_Text (Rms_Error_Box, Image_Of (Info.Rms_Error'image, No_Value_For => "0.0"));
      else
        Gui.Set_Text (Az_Pole_Box, "");
        Gui.Set_Text (Alt_Pole_Box, "");
        Gui.Set_Text (Pole_Error_Box, "");
        Gui.Set_Text (Pole_Angle_Box, "");
        Gui.Set_Text (Ortho_Error_Box, "");
        Gui.Set_Text (Az_Knob_Left_Box, "");
        Gui.Set_Text (Alt_Knob_Down_Box, "");
        Gui.Set_Text (Modeling_Terms_Box, "");
        Gui.Set_Text (Rms_Error_Box, "");
      end if;
    end;
    Show_Camera_Information;
    if Focuser_Client.Server_Exists then
      Show_Focus_Information;
    end if;
  end Show;


  procedure Handle_Setup_Action is
  begin
    Perform_Setup_Action.all;
  end Handle_Setup_Action;


  procedure Handle_Setup_Control is
  begin
    Perform_Setup_Control.all;
  end Handle_Setup_Control;


  procedure Handle_Setup_Command_Change is

    Setup_Command_Image : constant String := Text.Identifier_Of (Gui.Contents_Of (Setup_Command_Box));

  begin -- Handle_Setup_Command_Change
    The_Setup_Command := Setup_Command'value(Setup_Command_Image);
    Setup_Command_Change := True;
  end Handle_Setup_Command_Change;


  procedure Define_Page (Group : Gui.Group) is

    Button_Group : constant Gui.Group := Gui.Create (Group, Gui.Horizontal);

    First_Setup_Command : constant Setup_Command := (if Focuser_Client.Server_Exists then
                                                       Setup_Command'first
                                                     else
                                                       Setup_Command_No_Fucuser'first);
  begin
    Setup_Action_Button := Gui.Create (Button_Group, Handler => Handle_Setup_Action'access);
    Gui.Disable (Setup_Action_Button);
    Setup_Control_Button := Gui.Create (Button_Group, Handler => Handle_Setup_Control'access);
    Gui.Disable (Setup_Control_Button);

    Setup_Command_Box := Gui.Create (Group, Command_Label, Handle_Setup_Command_Change'access);

    for Value in First_Setup_Command .. Setup_Command'last  loop
      Gui.Add_Text (Setup_Command_Box, Text.Legible_Of (Value'img));
    end loop;
    The_Setup_Command := First_Setup_Command;
    Gui.Select_Text (Setup_Command_Box, Text.Legible_Of (The_Setup_Command'img));

    Picture_Ra := Gui.Create (Group, "Picture RA");
    Picture_Dec := Gui.Create (Group, "Picture DEC");

    Align_Points := Gui.Create (Group, "Align Points");

    Az_Pole_Box := Gui.Create (Group, "Az Pole");
    Alt_Pole_Box := Gui.Create (Group, "Alt Pole");
    Pole_Error_Box := Gui.Create (Group, "Pole Error");
    Pole_Angle_Box := Gui.Create (Group, "Pole Angle");
    Ortho_Error_Box := Gui.Create (Group, "Cone Error");
    Az_Knob_Left_Box := Gui.Create (Group, "Knob Turns <");
    Alt_Knob_Down_Box := Gui.Create (Group, "Knob Turns v");
    Modeling_Terms_Box := Gui.Create (Group, "Model Terms");
    Rms_Error_Box := Gui.Create (Group, "RMS Error");
    Camera_Model_Box := Gui.Create (Group, "Camera");
    Camera_State_Box := Gui.Create (Group, "Camera State");
    if Focuser_Client.Server_Exists then
      Focuser_Model_Box := Gui.Create (Group, "Focuser");
      Focus_State_Box := Gui.Create (Group, "Focus State");
      Half_Flux_Box := Gui.Create (Group, "Half Flux");
      Focus_HFD_Box := Gui.Create (Group, "Focus HFD");
      Focus_Position_Box := Gui.Create (Group, "Auto Focus");
    end if;
  end Define_Page;

end User.Setup;
