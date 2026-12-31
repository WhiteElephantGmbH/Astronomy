-- *********************************************************************************************************************
-- *                           (c) 2026 by White Elephant GmbH, Schaffhausen, Switzerland                              *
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

pragma Build (Description => "GUI Test",
              Version  => (1, 0, 0, 0),
              Kind     => Windows,
              Icon     => False,
              Compiler => "GNAT\14.2");

with Ada.Streams;
with Application;
with Gui;
with Rt;
with Traces;

procedure Gui_Test is

  package Log is new Traces ("Gui_Test");

  Page                                                   : Gui.Page;
  Speed, Handbox, Direction_Buttons, Top, Middle, Bottom : Gui.Group;
  Slower, Faster                                         : Gui.Button with Unreferenced;
  Speed_Value                                            : Gui.Value_Box;
  Speed_Index                                            : Natural := 1;
  Speed_Button_Size                                      : constant := 44;
  Up                                                     : Gui.Button;
  Left, Center, Right, Down                              : Gui.Button with Unreferenced;

  Slider_Page    : Gui.Page;
  Sliders        : Gui.Group;
  Slider_Group   : Gui.Group;
  Slider_Row     : Gui.Group;
  Button_Row     : Gui.Group;
  Slider         : Gui.Track_Bar;
  Slider_Value   : Gui.Value_Box;
  Reset_Button   : Gui.Button with Unreferenced;
  Toggle_Button  : Gui.Button with Unreferenced;

  type Tone is (Shadows, Midtones, Highlights);

  Vertical_Group  : Gui.Group;
  Tone_Row        : Gui.Group;
  Tone_Buttons    : Gui.Group;
  Tone_Sliders    : array (Tone) of Gui.Track_Bar;
  Tone_Values     : array (Tone) of Gui.Value_Box;
  Initial_Tones   : constant array (Tone) of Natural := [10, 50, 90];
  Vertical_Reset  : Gui.Button with Unreferenced;
  Vertical_Toggle : Gui.Button with Unreferenced;


  Exposure_Box, Sensitivity_Box : Gui.Plain_Combo_Box;
  Exact_Match_Box               : Gui.Plain_Combo_Box;
  Alternate_Exposures           : Boolean := False;


  procedure Selection_Changed is
  begin
    Gui.Set_Status_Line ("EXPOSURE: " & Gui.Contents_Of (Exposure_Box) &
                         "  ISO: " & Gui.Contents_Of (Sensitivity_Box));
  end Selection_Changed;


  procedure Reset_Selections is
  begin
    Gui.Select_Text (Exposure_Box, (if Alternate_Exposures then "5 s" else "30 s"));
    Gui.Select_Text (Sensitivity_Box, "6400");
    Selection_Changed;
  end Reset_Selections;


  procedure Populate_Exposures is
  begin
    Gui.Clear_Contents_Of (Exposure_Box);
    if Alternate_Exposures then
      Gui.Add_Text (Exposure_Box, "1/100 s");
      Gui.Add_Text (Exposure_Box, "1/15 s");
      Gui.Add_Text (Exposure_Box, "1 s");
      Gui.Add_Text (Exposure_Box, "5 s");
    else
      Gui.Add_Text (Exposure_Box, "5 s");
      Gui.Add_Text (Exposure_Box, "10 s");
      Gui.Add_Text (Exposure_Box, "30 s");
      Gui.Add_Text (Exposure_Box, "60 s");
      Gui.Add_Text (Exposure_Box, "120 s");
    end if;
  end Populate_Exposures;


  procedure Change_Exposures is
  begin
    Alternate_Exposures := not Alternate_Exposures;
    Populate_Exposures;
    Reset_Selections;
  end Change_Exposures;


  procedure Toggle_Selections is
  begin
    if Gui.Is_Enabled (Exposure_Box) then
      Gui.Disable (Exposure_Box);
      Gui.Disable (Sensitivity_Box);
    else
      Gui.Enable (Exposure_Box);
      Gui.Enable (Sensitivity_Box);
    end if;
  end Toggle_Selections;



  procedure Test_Exact_Matching is

    procedure Check (Expected  : String;
                     Operation : String) is
      Actual : constant String := Gui.Contents_Of (Exact_Match_Box);
    begin
      if Actual /= Expected then
        Gui.Set_Status_Line ("FAILED: " & Operation);
        raise Program_Error with Operation & ": expected " & Expected & ", got " & Actual;
      end if;
    end Check;

  begin
    Gui.Clear_Contents_Of (Exact_Match_Box);
    Gui.Add_Text (Exact_Match_Box, "1000");
    Gui.Add_Text (Exact_Match_Box, "100");

    Gui.Select_Text (Exact_Match_Box, "100");
    Check ("100", "Select exact match");

    Gui.Select_Text (Exact_Match_Box, "10");
    Check ("100", "Select missing prefix");

    Gui.Remove_Text (Exact_Match_Box, "10");
    Check ("100", "Remove missing prefix");

    Gui.Select_Text (Exact_Match_Box, "1000");
    Check ("1000", "Longer entry still present");

    Gui.Remove_Text (Exact_Match_Box, "100");
    Gui.Select_Text (Exact_Match_Box, "1000");
    Check ("1000", "Remove exact match");

    Gui.Select_Text (Exact_Match_Box, "100");
    Check ("1000", "Removed entry not selected");

    Gui.Set_Status_Line ("EXACT MATCH TEST PASSED");
  end Test_Exact_Matching;


  procedure Test_Selections is
    Dummy        : Gui.Page;
    Settings     : constant Gui.Group := Gui.Create (Dummy, "Selections");
    Camera_Group : constant Gui.Group := Gui.Create (Settings, Gui.Vertical,
                                                       Equal_Cells => False, Title => "Camera Settings");
    Exposure_Row    : constant Gui.Group := Gui.Create (Camera_Group, Gui.Horizontal);
    Sensitivity_Row : Gui.Group;
    Buttons         : Gui.Group;
    Reset, Toggle, Change, Exact_Match : Gui.Button with Unreferenced;
  begin
    Gui.Create_Label (Exposure_Row, "Exposure");
    Exposure_Box := Gui.Create (Exposure_Row,
                                Name    => "",
                                Handler => Selection_Changed'unrestricted_access,
                                Style   => [others => False]);
    Sensitivity_Row := Gui.Create (Camera_Group, Gui.Horizontal);
    Gui.Create_Label (Sensitivity_Row, "Sensitivity");
    Sensitivity_Box := Gui.Create (Sensitivity_Row,
                                   Name    => "",
                                   Handler => Selection_Changed'unrestricted_access,
                                   Style   => [others => False]);
    Populate_Exposures;
    Gui.Add_Text (Sensitivity_Box, "100");
    Gui.Add_Text (Sensitivity_Box, "400");
    Gui.Add_Text (Sensitivity_Box, "800");
    Gui.Add_Text (Sensitivity_Box, "1600");
    Gui.Add_Text (Sensitivity_Box, "3200");
    Gui.Add_Text (Sensitivity_Box, "6400");
    Reset_Selections;
    Exact_Match_Box := Gui.Create (Camera_Group, "Exact match", Style => [others => False]);
    Buttons := Gui.Create (Camera_Group, Gui.Vertical);
    Reset := Gui.Create (Buttons, "Reset", Reset_Selections'unrestricted_access);
    Toggle := Gui.Create (Buttons, "Toggle", Toggle_Selections'unrestricted_access);
    Change := Gui.Create (Buttons, "Change exposures", Change_Exposures'unrestricted_access);
    Exact_Match := Gui.Create (Buttons, "Test exact matching", Test_Exact_Matching'unrestricted_access);
  end Test_Selections;


  procedure Test_Titled_Controls is
    Content : constant Gui.Group := Gui.Create (Page, "Titles");
    Nested  : Gui.Group;
    Ra, Dec, Untitled, Other : Gui.Plain_Edit_Box with Unreferenced;
    Camera : Gui.Plain_Combo_Box;
  begin
    Ra := Gui.Create (Content, "RA", "16h 41m 40s");
    Dec := Gui.Create (Content, "Declination", "+36 27 54");
    Camera := Gui.Create (Content, "Camera");
    Gui.Add_Text (Camera, "Canon EOS 6D");
    Gui.Select_Text (Camera, "Canon EOS 6D");
    Untitled := Gui.Create (Content, Initial_Text => "Untitled edit box");
    Nested := Gui.Create (Content, Gui.Vertical, Equal_Cells => False, Title => "Independent group");
    Other := Gui.Create (Nested, "Az", "245 12 30");
  end Test_Titled_Controls;


  procedure Slider_Changed is
  begin
    Gui.Set_Text (Slider_Value, Natural'image (Gui.Get_Position (Slider)));
  end Slider_Changed;


  procedure Reset_Slider is
  begin
    Gui.Set_Position (Slider, 50);
    Slider_Changed;
  end Reset_Slider;


  procedure Toggle_Slider is
  begin
    if Gui.Is_Enabled (Slider) then
      Gui.Disable (Slider);
    else
      Gui.Enable (Slider);
    end if;
  end Toggle_Slider;


  procedure Tone_Changed (Item : Tone) is
  begin
    Gui.Set_Text (Tone_Values (Item), Natural'image (Gui.Get_Position (Tone_Sliders (Item))));
  end Tone_Changed;


  procedure Shadows_Changed is
  begin
    Tone_Changed (Shadows);
  end Shadows_Changed;


  procedure Midtones_Changed is
  begin
    Tone_Changed (Midtones);
  end Midtones_Changed;


  procedure Highlights_Changed is
  begin
    Tone_Changed (Highlights);
  end Highlights_Changed;


  procedure Reset_Vertical is
  begin
    for Item in Tone loop
      Gui.Set_Position (Tone_Sliders (Item), Initial_Tones (Item));
      Tone_Changed (Item);
    end loop;
  end Reset_Vertical;


  procedure Toggle_Vertical is
    Enabled : constant Boolean := Gui.Is_Enabled (Tone_Sliders (Shadows));
  begin
    for Item in Tone loop
      if Enabled then
        Gui.Disable (Tone_Sliders (Item));
      else
        Gui.Enable (Tone_Sliders (Item));
      end if;
    end loop;
  end Toggle_Vertical;


  procedure Return_To_Target (Event : Gui.Button_Event) is
  begin
    case Event is
    when Gui.Pressed =>
      Gui.Set_Status_Line ("return to target");
    when Gui.Released =>
      null;
    end case;
  end Return_To_Target;


  procedure Move_Up (Event : Gui.Button_Event) is
  begin
    case Event is
    when Gui.Pressed =>
      Gui.Set_Status_Line ("move up");
    when Gui.Released =>
      Gui.Set_Status_Line ("stop moving up");
    end case;
  end Move_Up;


  procedure Move_Down (Event : Gui.Button_Event) is
  begin
    case Event is
    when Gui.Pressed =>
      Gui.Set_Status_Line ("move down");
    when Gui.Released =>
      Gui.Set_Status_Line ("stop moving down");
    end case;
  end Move_Down;


  procedure Move_Left (Event : Gui.Button_Event) is
  begin
    case Event is
    when Gui.Pressed =>
      Gui.Set_Status_Line ("move left");
    when Gui.Released =>
      Gui.Set_Status_Line ("stop moving left");
    end case;
  end Move_Left;


  procedure Move_Right (Event : Gui.Button_Event) is
  begin
    case Event is
    when Gui.Pressed =>
      Gui.Set_Status_Line ("move right");
    when Gui.Released =>
      Gui.Set_Status_Line ("stop moving right");
    end case;
  end Move_Right;


  procedure Show_Speed is
  begin
    case Speed_Index is
    when 0 => Gui.Set_Text (Speed_Value, "7.50""/s");
    when 1 => Gui.Set_Text (Speed_Value, "14.99""/s");
    when others => Gui.Set_Text (Speed_Value, "29.98""/s");
    end case;
  end Show_Speed;


  procedure Decrease_Speed is
  begin
    if Speed_Index > 0 then
      Speed_Index := Speed_Index - 1;
      Show_Speed;
    end if;
  end Decrease_Speed;


  procedure Increase_Speed is
  begin
    if Speed_Index < 2 then
      Speed_Index := Speed_Index + 1;
      Show_Speed;
    end if;
  end Increase_Speed;


  Targets : Gui.List_View;

  type Target is (M11, M13, M27, M31, M57, M1, M3, M5, M8, M16, M17, M20, M33, M42, M45,
                  M51, M63, M64, M81, M82, M92, M101, M104, M110);

  Present : array (Target) of Boolean := [others => False];


  function Target_Text (For_Column       : Natural;
                        With_Information : Gui.Information) return String is
    Item : constant Target := Target'val (Gui.Value_Of (With_Information));
  begin
    case For_Column is
    when 0 => return Target'image (Item);
    when 1 =>
      case Item is
      when M11 | M45 => return "Open cluster";
      when M13 | M3 | M5 | M92 => return "Globular cluster";
      when M27 | M57 => return "Planetary nebula";
      when M31 | M33 | M51 | M63 | M64 | M81 | M82 | M101 | M104 | M110 => return "Galaxy";
      when M1 => return "Supernova remnant";
      when M8 | M16 | M17 | M20 | M42 => return "Emission nebula";
      end case;
    when others => raise Program_Error;
    end case;
  end Target_Text;


  function Target_Color (For_Information : Gui.Information) return Gui.Color is
    Item : constant Target := Target'val (Gui.Value_Of (For_Information));
  begin
    case Item is
    when M11 | M45 =>
      return Gui.Blue;
    when M13 | M3 | M5 | M92 =>
      return Gui.Green;
    when M27 | M57 =>
      return Gui.Magenta;
    when M31 | M33 | M51 | M63 | M64 | M81 | M82 | M101 | M104 | M110 =>
      return Gui.Orange;
    when M1 =>
      return Gui.Red;
    when M8 | M16 | M17 | M20 | M42 =>
      return Gui.Brown;
    end case;
  end Target_Color;


  function Compare_Targets (For_Column         : Natural;
                            First_Information  : Gui.Information;
                            Second_Information : Gui.Information) return Gui.Relation is
    First  : constant String := Target_Text (For_Column, First_Information);
    Second : constant String := Target_Text (For_Column, Second_Information);
  begin
    if First < Second then
      return Gui.Less_Than;
    elsif First > Second then
      return Gui.Greater_Than;
    else
      return Gui.Equal_To;
    end if;
  end Compare_Targets;


  procedure Target_Selected (Item : Gui.Information) is
  begin
    Gui.Set_Status_Line ("TARGET: " & Target_Text (0, Item));
  end Target_Selected;


  procedure Populate_Targets is
  begin
    Gui.Remove_All_From (Targets);
    Present := [others => False];
    for Item in M11 .. M57 loop
      Gui.Add_Data (Targets, Gui.Information_Of (Target'pos (Item)));
      Present(Item) := True;
    end loop;
  end Populate_Targets;


  procedure Clear_Targets is
  begin
    Gui.Remove_All_From (Targets);
    Present := [others => False];
    Gui.Set_Status_Line ("TARGETS CLEARED");
  end Clear_Targets;


  procedure Add_Target is
  begin
    for Item in Target loop
      if not Present(Item) then
        Gui.Add_Data (Targets, Gui.Information_Of (Target'pos(Item)));
        Present(Item) := True;
        Gui.Set_Status_Line ("ADDED: " & Target'image(Item));
        return;
      end if;
    end loop;
    Gui.Set_Status_Line ("ALL TARGETS PRESENT");
  end Add_Target;


  procedure Remove_Target is
    Selection : constant Gui.Information_Array := Gui.Selected_Information_From (Targets);
  begin
    for Item of Selection loop
      Gui.Remove_Data (Targets, Item);
      Present (Target'val(Gui.Value_Of (Item))) := False;
    end loop;
    if Selection'length = 0 then
      Gui.Set_Status_Line ("NO TARGET SELECTED");
    else
      Gui.Set_Status_Line ("TARGETS REMOVED");
    end if;
  end Remove_Target;


  procedure Test_Targets is
    Dummy      : Gui.Page;
    Content    : constant Gui.Group := Gui.Create (Dummy, "Targets");
    Buttons    : Gui.Group;
    Name, Kind : Gui.Column with Unreferenced;
    Reset, Clear, Add, Remove : Gui.Button with Unreferenced;
  begin
    Targets := Gui.Create (Content,
                           Target_Text'unrestricted_access,
                           Get_Color     => Target_Color'unrestricted_access,
                           Compare       => Compare_Targets'unrestricted_access,
                           Click_Handler => Target_Selected'unrestricted_access,
                           Click         => Gui.Single_Click);
    Name := Gui.Add_Column (Targets, "Object");
    Kind := Gui.Add_Column (Targets, "Type");
    Gui.Add_Gridlines (Targets);
    Populate_Targets;
    Buttons := Gui.Create (Content, Gui.Horizontal);
    Reset := Gui.Create (Buttons, "Reset", Populate_Targets'unrestricted_access);
    Clear := Gui.Create (Buttons, "Clear", Clear_Targets'unrestricted_access);
    Buttons := Gui.Create (Content, Gui.Horizontal);
    Add := Gui.Create (Buttons, "Add", Add_Target'unrestricted_access);
    Remove := Gui.Create (Buttons, "Remove", Remove_Target'unrestricted_access);
  end Test_Targets;


  Processing_Bar, Exposure_Bar : Gui.Progress_Bar;

  task Progress_Test is
    entry Start;
    entry Stop;
    entry Reset;
    entry Shutdown;
  end Progress_Test;


  task body Progress_Test is
    Running    : Boolean := False;
    Processing : Natural := 0;
    Exposure   : Natural := 0;
  begin
    loop
      select
        accept Start do
          Running := Processing < 100 or else Exposure < 30;
        end Start;
      or
        accept Stop do
          Running := False;
        end Stop;
      or
        accept Reset do
          Running := False;
          Processing := 0;
          Exposure := 0;
          Gui.Report_Progress (Processing_Bar, 0);
          Gui.Report_Progress (Exposure_Bar, 0);
        end Reset;
      or
        accept Shutdown;
        exit;
      or
        when Running => delay until Rt.In_Future (1.0);
          if Processing < 100 then
            Processing := Processing + 5;
            Gui.Report_Progress (Processing_Bar, Processing);
          end if;
          if Exposure < 30 then
            Exposure := Exposure + 1;
            Gui.Increment_Progress (Exposure_Bar);
          end if;
          Running := Processing < 100 or else Exposure < 30;
      end select;
    end loop;
  exception
  when Occurrence : others =>
    Log.Termination (Occurrence);
  end Progress_Test;


  procedure Start_Progress is
  begin
    Progress_Test.Start;
  end Start_Progress;


  procedure Stop_Progress is
  begin
    Progress_Test.Stop;
  end Stop_Progress;


  procedure Reset_Progress is
  begin
    Progress_Test.Reset;
  end Reset_Progress;


  procedure Termination is
  begin
    Progress_Test.Shutdown;
  end Termination;


  procedure Test_Progress is
    Dummy         : Gui.Page;
    Content       : constant Gui.Group := Gui.Create (Dummy, "Progress");
    Bars          : constant Gui.Group := Gui.Create (Content, Gui.Vertical, Equal_Cells => False);
    Buttons       : Gui.Group;
    Start, Stop, Reset : Gui.Button with Unreferenced;
  begin
    Gui.Create_Label (Bars, "Processing");
    Processing_Bar := Gui.Create (Bars);
    Gui.Define_Range (Processing_Bar, 100, 5);
    Gui.Set_Color (Processing_Bar, Gui.Green);
    Gui.Create_Label (Bars, "Exposure");
    Exposure_Bar := Gui.Create (Bars);
    Gui.Define_Range (Exposure_Bar, 30);
    Gui.Set_Color (Exposure_Bar, Gui.Blue);
    Buttons := Gui.Create (Content, Gui.Horizontal);
    Start := Gui.Create (Buttons, "Start", Start_Progress'unrestricted_access);
    Stop := Gui.Create (Buttons, "Stop", Stop_Progress'unrestricted_access);
    Reset := Gui.Create (Content, "Reset", Reset_Progress'unrestricted_access);
  end Test_Progress;


  Use_Darks, Use_Flats : Gui.Check_Box;


  procedure Options_Changed is
  begin
    Gui.Set_Status_Line ("DARKS: " & Boolean'image (Gui.Is_Checked (Use_Darks)) &
                         "  FLATS: " & Boolean'image (Gui.Is_Checked (Use_Flats)));
  end Options_Changed;


  procedure Reset_Options is
  begin
    Gui.Set (Use_Darks);
    Gui.Clear (Use_Flats);
    Options_Changed;
  end Reset_Options;


  procedure Toggle_Options is
  begin
    if Gui.Is_Enabled (Use_Darks) then
      Gui.Disable (Use_Darks);
      Gui.Disable (Use_Flats);
    else
      Gui.Enable (Use_Darks);
      Gui.Enable (Use_Flats);
    end if;
  end Toggle_Options;


  procedure Test_Options is
    Dummy       : Gui.Page;
    Options     : constant Gui.Group := Gui.Create (Dummy, "Options");
    Calibration : constant Gui.Group := Gui.Create (Options, Gui.Vertical, "Calibration", Equal_Cells => False);
    Buttons     : constant Gui.Group := Gui.Create (Options, Gui.Vertical);
    Reset       : Gui.Button with Unreferenced;
    Toggle      : Gui.Button with Unreferenced;
  begin
    Use_Darks := Gui.Create (Calibration, "Use darks", Options_Changed'unrestricted_access);
    Use_Flats := Gui.Create (Calibration, "Use flats", Options_Changed'unrestricted_access);
    Reset := Gui.Create (Buttons, "Reset", Reset_Options'unrestricted_access);
    Toggle := Gui.Create (Buttons, "Toggle", Toggle_Options'unrestricted_access);
    Reset_Options;
  end Test_Options;


  Messages : Gui.Text_View;


  procedure Append_Messages is
  begin
    Gui.Append_To (Messages, "INFO: ", Gui.Blue);
    Gui.Append_Line_To (Messages, "Processing image");
    Gui.Append_Line_To (Messages, "WARNING: This is a simulated warning", Gui.Orange);
    Gui.Append_Line_To (Messages, "ERROR: This is a simulated error", Gui.Red);
    Gui.Append_Line_To (Messages, "Processing complete", Gui.Green);
  end Append_Messages;


  procedure Clear_Messages is
  begin
    Gui.Clear (Messages);
  end Clear_Messages;


  procedure Test_Messages is
    Dummy         : Gui.Page;
    Content       : constant Gui.Group := Gui.Create (Dummy, "Messages");
    Buttons       : Gui.Group;
    Append_Button : Gui.Button with Unreferenced;
    Clear_Button  : Gui.Button with Unreferenced;
  begin
    Messages := Gui.Create (Content, Word_Wrapping => True);
    Buttons := Gui.Create (Content, Gui.Vertical);
    Append_Button := Gui.Create (Buttons, "Append", Append_Messages'unrestricted_access);
    Clear_Button := Gui.Create (Buttons, "Clear", Clear_Messages'unrestricted_access);
    Append_Messages;
  end Test_Messages;


  procedure Test_Detached_Window is
    -- Embedded 4 x 4 bitmap with four coloured quadrants.
    Picture : constant Ada.Streams.Stream_Element_Array :=
      [
       66, 77, 102, 0, 0, 0, 0, 0, 0, 0, 54, 0, 0, 0, 40, 0,
       0, 0, 4, 0, 0, 0, 4, 0, 0, 0, 1, 0, 24, 0, 0, 0,
       0, 0, 48, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
       0, 0, 0, 0, 0, 0, 0, 0, 255, 0, 0, 255, 0, 255, 0, 0,
       255, 0, 0, 0, 255, 0, 0, 255, 0, 255, 0, 0, 255, 0, 255, 0,
       0, 255, 0, 0, 255, 255, 255, 255, 255, 255, 255, 0, 0, 255, 0, 0,
       255, 255, 255, 255, 255, 255];
    Window  : constant Gui.Detached_Window := Gui.Create ("Detached Test", (350, 50, 400, 300));
  begin
    Gui.Show (Window, Picture);
  end Test_Detached_Window;


  Astronomy_Item : Gui.Checked_Menu_Item;


  procedure Change_Color_Mode (Unused_Item : Gui.Information) is
    pragma Unreferenced (Unused_Item);
  begin
    Gui.Set_Color_Mode (if Gui.Is_Set (Astronomy_Item) then Gui.Astronomy else Gui.Normal);
  end Change_Color_Mode;


  Resize_Page : Gui.Page;
  Wide_Group  : Gui.Group;
  Tall_Group  : Gui.Group;

  procedure Test_Dynamic_Minimum is
    Content : constant Gui.Group := Gui.Create (Resize_Page, "Resize");
    Values  : Gui.Group;
    Value   : Gui.Value_Box with Unreferenced;
  begin
    Gui.Create_Label (Content, "Dynamic minimum size test");
    Wide_Group := Gui.Create (Content, Gui.Horizontal, "Wide group", Equal_Cells => False);
    for Index in 1 .. 2 loop
      Values := Gui.Create (Wide_Group, Gui.Horizontal, "Position" & Index'image, Equal_Cells => False);
      Gui.Create (Values, Gui.Arrow_Left, Button_Size => 30);
      Value := Gui.Create (Values, Initial_Text => "12500", Minimum_Width => 180);
      Gui.Create (Values, Gui.Arrow_Right, Button_Size => 30);
    end loop;
    Tall_Group := Gui.Create (Content, Gui.Vertical, "Tall group", Equal_Cells => False);
    for Index in 1 .. 16 loop
      Value := Gui.Create (Tall_Group, Initial_Text => "Position" & Index'image, Minimum_Width => 90);
    end loop;
    Gui.Hide (Wide_Group);
    Gui.Hide (Tall_Group);
  end Test_Dynamic_Minimum;


  Handbox_Enabled : Boolean := True;
  Directions_Enabled : Boolean := True;
  Up_Enabled : Boolean := True;

  procedure Toggle_Handbox is
  begin
    Handbox_Enabled := not Handbox_Enabled;
    if Handbox_Enabled then
      Gui.Enable (Handbox);
    else
      Gui.Disable (Handbox);
    end if;
  end Toggle_Handbox;


  procedure Toggle_Directions is
  begin
    Directions_Enabled := not Directions_Enabled;
    if Directions_Enabled then
      Gui.Enable (Direction_Buttons);
    else
      Gui.Disable (Direction_Buttons);
    end if;
  end Toggle_Directions;


  procedure Toggle_Up is
  begin
    Up_Enabled := not Up_Enabled;
    if Up_Enabled then
      Gui.Enable (Up);
    else
      Gui.Disable (Up);
    end if;
  end Toggle_Up;


  procedure Toggle_Visibility (Item : Gui.Group) is
  begin
    if Gui.Is_Hidden (Item) then
      Gui.Show (Item);
    else
      Gui.Hide (Item);
    end if;
  end Toggle_Visibility;


  procedure Toggle_Group (Item : Gui.Information) is
  begin
    case Gui.Value_Of (Item) is
    when 1 => Toggle_Handbox;
    when 2 => Toggle_Directions;
    when 3 => Toggle_Up;
    when 4 => Toggle_Visibility (Handbox);
    when 5 => Toggle_Visibility (Direction_Buttons);
    when 6 => Toggle_Visibility (Speed);
    when 7 => Toggle_Visibility (Slider_Group);
    when 8 => Toggle_Visibility (Vertical_Group);
    when 9 => Toggle_Visibility (Wide_Group);
    when 10 => Toggle_Visibility (Tall_Group);
    when others => raise Program_Error;
    end case;
  end Toggle_Group;


  procedure Startup is
    Options  : constant Gui.Menu := Gui.Add_Menu ("Options");
    Tests    : constant Gui.Menu := Gui.Add_Menu ("Group Tests");
    Column   : Gui.Group;
    Handlers : constant array (Tone) of Gui.Action_Routine :=
      [Shadows_Changed'unrestricted_access, Midtones_Changed'unrestricted_access,
       Highlights_Changed'unrestricted_access];
  begin
    Astronomy_Item := Gui.Add_Menu_Item ("Astronomy Mode", Options, Change_Color_Mode'unrestricted_access);
    if Gui.Is_Astronomy_Mode then
      Gui.Set (Astronomy_Item);
    end if;
    declare
      Unused : Gui.Plain_Menu_Item;
    begin
      Unused := Gui.Add_Menu_Item ("Toggle Handbox", Tests, Toggle_Group'unrestricted_access,
                                   Gui.Information_Of (1));
      Unused := Gui.Add_Menu_Item ("Toggle Directions", Tests, Toggle_Group'unrestricted_access,
                                   Gui.Information_Of (2));
      Unused := Gui.Add_Menu_Item ("Toggle Up", Tests, Toggle_Group'unrestricted_access,
                                   Gui.Information_Of (3));
      Unused := Gui.Add_Menu_Item ("Show/Hide Handbox", Tests, Toggle_Group'unrestricted_access,
                                   Gui.Information_Of (4));
      Unused := Gui.Add_Menu_Item ("Show/Hide Directions", Tests, Toggle_Group'unrestricted_access,
                                   Gui.Information_Of (5));
      Unused := Gui.Add_Menu_Item ("Show/Hide Speed", Tests, Toggle_Group'unrestricted_access,
                                   Gui.Information_Of (6));
      Unused := Gui.Add_Menu_Item ("Show/Hide Horizontal Slider", Tests, Toggle_Group'unrestricted_access,
                                   Gui.Information_Of (7));
      Unused := Gui.Add_Menu_Item ("Show/Hide Tones", Tests, Toggle_Group'unrestricted_access,
                                   Gui.Information_Of (8));
      Unused := Gui.Add_Menu_Item ("Show/Hide Wide Group", Tests, Toggle_Group'unrestricted_access,
                                   Gui.Information_Of (9));
      Unused := Gui.Add_Menu_Item ("Show/Hide Tall Group", Tests, Toggle_Group'unrestricted_access,
                                   Gui.Information_Of (10));
    end;
    Handbox := Gui.Create (Page, "Handbox");
    Speed := Gui.Create (Handbox, Gui.Horizontal, Equal_Cells => False, Title => "Speed");
    Slower := Gui.Create (Speed, Gui.Arrow_Left, Decrease_Speed'unrestricted_access,
                          Button_Size => Speed_Button_Size);
    Speed_Value := Gui.Create (Speed, Initial_Text => "14.99""/s", Minimum_Width => 90);
    Faster := Gui.Create (Speed, Gui.Arrow_Right, Increase_Speed'unrestricted_access,
                          Button_Size => Speed_Button_Size);
    Direction_Buttons := Gui.Create (Handbox, Gui.Vertical,
                                     Expand      => Gui.Single,
                                     Ratio       => Gui.Square,
                                     Frame       => True);
    Top := Gui.Create (Direction_Buttons, Gui.Horizontal);
    Gui.Space (Top);
    Up := Gui.Create (Top, Gui.Arrow_Up,
                      Move_Up'unrestricted_access,
                      Expand => True);
    Gui.Space (Top);
    Middle := Gui.Create (Direction_Buttons, Gui.Horizontal);
    Left := Gui.Create (Middle, Gui.Arrow_Left,
                        Move_Left'unrestricted_access,
                        Expand => True);
    Center := Gui.Create (Middle, Gui.Cross_Symbol, Return_To_Target'unrestricted_access, Expand => True);
    Right := Gui.Create (Middle, Gui.Arrow_Right,
                         Move_Right'unrestricted_access,
                         Expand => True);
    Bottom := Gui.Create (Direction_Buttons, Gui.Horizontal);
    Gui.Space (Bottom);
    Down := Gui.Create (Bottom, Gui.Arrow_Down,
                        Move_Down'unrestricted_access,
                        Expand => True);
    Gui.Space (Bottom);
    Sliders := Gui.Create (Slider_Page, "Sliders");
    Slider_Group := Gui.Create (Sliders, Gui.Vertical, Equal_Cells => False, Title => "Horizontal slider");
    Slider_Row := Gui.Create (Slider_Group, Gui.Horizontal, Equal_Cells => False);
    Slider := Gui.Create (Slider_Row, Slider_Changed'unrestricted_access);
    Slider_Value := Gui.Create (Slider_Row, Initial_Text => "50", Minimum_Width => 50);
    Gui.Define_Range (Slider, 100);
    Gui.Define_Limits (Slider, 10, 90);
    Gui.Define_Tic_Frequency (Slider, 10);
    Gui.Set_Position (Slider, 50);
    Button_Row := Gui.Create (Slider_Group, Gui.Vertical);
    Reset_Button := Gui.Create (Button_Row, "Reset", Reset_Slider'unrestricted_access);
    Toggle_Button := Gui.Create (Button_Row, "Toggle", Toggle_Slider'unrestricted_access);
    Vertical_Group := Gui.Create (Sliders, Gui.Vertical, Expand => Gui.Single, Equal_Cells => False, Title => "Tones");
    Tone_Row := Gui.Create (Vertical_Group, Gui.Horizontal, Expand => Gui.Single);
    for Item in Tone loop
      Column := Gui.Create (Tone_Row, Gui.Vertical, Equal_Cells => False);
      Gui.Create_Label (Column, (case Item is
                                when Shadows    => "Shadows",
                                when Midtones   => "Midtones",
                                when Highlights => "Highlights"));
      Tone_Sliders (Item) := Gui.Create (Column, Gui.Vertical, Handlers (Item));
      Tone_Values (Item) := Gui.Create (Column, Initial_Text => "", Minimum_Width => 50, Expand => False);
      Gui.Define_Range (Tone_Sliders (Item), 100);
      Gui.Define_Limits (Tone_Sliders (Item), 10, 90);
      Gui.Define_Tic_Frequency (Tone_Sliders (Item), 10);
    end loop;
    Reset_Vertical;
    Tone_Buttons := Gui.Create (Vertical_Group, Gui.Vertical);
    Vertical_Reset := Gui.Create (Tone_Buttons, "Reset", Reset_Vertical'unrestricted_access);
    Vertical_Toggle := Gui.Create (Tone_Buttons, "Toggle", Toggle_Vertical'unrestricted_access);
    Test_Selections;
    Test_Titled_Controls;
    Test_Targets;
    Test_Progress;
    Test_Options;
    Test_Messages;
    Test_Dynamic_Minimum;
    Test_Detached_Window;
    Gui.Set_Status_Line ("READY");
  end Startup;

begin
  Gui.Execute (Application_Name    => Application.Title,
               Startup_Routine     => Startup'access,
               Termination_Routine => Termination'access,
               Initial_Metrics     => (0, 0, 1, 350));
end Gui_Test;
