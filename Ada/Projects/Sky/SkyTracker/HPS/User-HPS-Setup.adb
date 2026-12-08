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

package body User.HPS.Setup is

  Command_Label : constant String := "Command";

  Action_Button      : Gui.Button;
  Control_Button     : Gui.Button;
  Setup_Command_Box  : Gui.Plain_Combo_Box;
  Picture_Ra         : Gui.Plain_Edit_Box;
  Picture_Dec        : Gui.Plain_Edit_Box;
  Align_Points       : Gui.Plain_Edit_Box;
  Az_Pole_Box        : Gui.Plain_Edit_Box;
  Alt_Pole_Box       : Gui.Plain_Edit_Box;
  Pole_Error_Box     : Gui.Plain_Edit_Box;
  Pole_Angle_Box     : Gui.Plain_Edit_Box;
  Ortho_Error_Box    : Gui.Plain_Edit_Box;
  Az_Knob_Left_Box   : Gui.Plain_Edit_Box;
  Alt_Knob_Down_Box  : Gui.Plain_Edit_Box;
  Modeling_Terms_Box : Gui.Plain_Edit_Box;
  Rms_Error_Box      : Gui.Plain_Edit_Box;

  Camera_Model_Box : Gui.Plain_Edit_Box;
  Camera_State_Box : Gui.Plain_Edit_Box;

  Focuser_Model_Box  : Gui.Plain_Edit_Box;
  Focus_State_Box    : Gui.Plain_Edit_Box;
  Half_Flux_Box      : Gui.Plain_Edit_Box;
  Focus_HFD_Box      : Gui.Plain_Edit_Box;
  Focus_Position_Box : Gui.Plain_Edit_Box;

  The_Setup_Command : Setup_Command;

  The_Alignment_Points : Natural := 0;

  Is_Focusing : Boolean := False;

  Perform_Action  : Procedure_Access := No_Operation'access;
  Perform_Control : Procedure_Access := No_Operation'access;


  procedure Perform_Align is
  begin
    Signal_Action (Align);
    Set_Setup_Active;
  end Perform_Align;


  procedure Perform_Clear is
  begin
    Set_Setup_Active;
    Alignment.Clear;
  end Perform_Clear;


  procedure Perform_Command is
  begin
    Set_Setup_Active;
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
  end Perform_Command;


  procedure Define_Buttons (Left  : Left_Button;
                            Right : Right_Button) is


    procedure Enable_Action (The_Text   : String;
                             The_Action : Procedure_Access) is
    begin
      Enable (Action_Button, The_Text);
      Perform_Action := The_Action;
    end Enable_Action;

    procedure Enable_Command is
    begin
      Enable (Action_Button, "Do");
      Perform_Action := Perform_Command'access;
    end Enable_Command;

    procedure Enable_Control (The_Text    : String;
                              The_Control : Procedure_Access) is
    begin
      Enable (Control_Button, The_Text);
      Perform_Control := The_Control;
    end Enable_Control;

  begin -- Define_Buttons
    case Left is
    when Disable =>
      Disable (Action_Button);
      Perform_Action := No_Operation'access;
      case Right is
      when Disable =>
        Disable (Control_Button);
      when Park =>
        Enable_Control ("Park", Perform_Park'access);
      when Stop =>
        Enable_Control ("Stop", Perform_Stop'access);
      when Unpark =>
        Enable_Control ("Unpark", Perform_Unpark'access);
      end case;
    when Commands =>
      case Right is
      when Park =>
        Enable_Command;
        if Alignment.Ready then
          Enable_Action ("Align", Perform_Align'access);
          if Alignment.Star_Count > 0 then
            Enable_Control ("Clear", Perform_Clear'access);
            return;
          end if;
        end if;
        Enable_Control ("Park", Perform_Park'access);
      when Stop =>
        case The_Setup_Command is
        when Auto_Focus =>
          if not Setup_Is_Active then
            Enable_Command;
          end if;
        when Build_Pointing_Model =>
          Disable (Action_Button);
        when Take_Darks | Take_Flats =>
          if Processing_Enabled then
            Enable_Command;
          else
            Disable (Action_Button);
          end if;
        end case;
        Enable_Control ("Stop", Perform_Stop'access);
      when others =>
        raise Program_Error;
      end case;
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
          Set_Setup_Active;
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


  procedure Handle_Action is
  begin
    Perform_Action.all;
  end Handle_Action;


  procedure Handle_Control is
  begin
    Perform_Control.all;
  end Handle_Control;


  procedure Handle_Setup_Command_Change is
    Setup_Command_Image : constant String := Text.Identifier_Of (Gui.Contents_Of (Setup_Command_Box));
  begin
    The_Setup_Command := Setup_Command'value(Setup_Command_Image);
    Set_New_Setup_Command;
  end Handle_Setup_Command_Change;


  procedure Define_Page (Group : Gui.Group) is

    Button_Group : constant Gui.Group := Gui.Create (Group, Gui.Horizontal);

    First_Command : constant Setup_Command := (if Focuser_Client.Server_Exists then
                                                 Setup_Command'first
                                               else
                                                 Setup_Command_No_Fucuser'first);
  begin
    Action_Button := Gui.Create (Button_Group, Handler => Handle_Action'access);
    Gui.Disable (Action_Button);
    Control_Button := Gui.Create (Button_Group, Handler => Handle_Control'access);
    Gui.Disable (Control_Button);

    Setup_Command_Box := Gui.Create (Group, Command_Label, Handle_Setup_Command_Change'access);

    for Value in First_Command .. Setup_Command'last  loop
      Gui.Add_Text (Setup_Command_Box, Text.Legible_Of (Value'img));
    end loop;
    The_Setup_Command := First_Command;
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

end User.HPS.Setup;
