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

with Acquisition.Parameter;
with Camera;
with Lexicon;
with Feeder;
with Receiver;
with Renderer;
with Stellarium;
with Storage;
with Text;

package body User.Viewer is

  Operation_Button : Gui.Button;
  Progress_Group   : Gui.Group;
  Count_Group      : Gui.Group;
  Progress_Bar     : Gui.Progress_Bar;
  Count_Box        : Gui.Value_Box;

  The_Operation       : Operation := Disabled;
  The_Picture_Count   : Natural := 0 with Atomic;
  The_Displayed_Count : Natural := 0;

  type Calibration_Parameters is record
    Telescope_Model : Units.Telescope_Model;
    Lens_Multiplier : Units.Lens_Multiplier;
    Camera_Model    : Units.Camera_Model;
    Camera_Settings : Acquisition.Camera_Settings;
  end record;

  The_Calibration_Parameters : Calibration_Parameters;
  Calibration_Checked : Boolean := False with Atomic;

  Tracked_Target_Box : Gui.Value_Box;
  Telescope_Name     : Gui.Value_Box;
  Camera_Name        : Gui.Value_Box;
  Focal_Factor_Box   : Gui.Value_Box;

  The_Parameter_Target : Name.Id := Name.No_Id;

  Exposure_Box    : Gui.Plain_Combo_Box;
  Sensitivity_Box : Gui.Plain_Combo_Box;

  Acquisition_Controls : Gui.Group;
  The_Camera_Model     : Units.Camera_Model := Units.Unknown_Camera;

  Shadows_Slider    : Gui.Track_Bar;
  Midtones_Slider   : Gui.Track_Bar;
  Highlights_Slider : Gui.Track_Bar;
  Amount_Slider     : Gui.Track_Bar;
  Multiplier_Slider : Gui.Track_Bar;

  Shadows_Display    : Gui.Value_Box;
  Midtones_Display   : Gui.Value_Box;
  Highlights_Display : Gui.Value_Box;
  Amount_Display     : Gui.Value_Box;
  Multiplier_Display : Gui.Value_Box;

  -- Slider Maximum Positions
  Shadows_Maximum    : constant := 1000; -- 0 .. 1000 correspond to values 0.00000 .. 0.01000
  Midtones_Maximum   : constant := 999;  -- 0 .. 999  correspond to values 0.00001 .. 0.01000
  Highlights_Maximum : constant := 9999; -- 0 .. 9999 correspond to values 0.00010 .. 1.00000
  Amount_Maximum     : constant := 100;  -- 0 .. 100  correspond to values 0.0 .. 1.00
  Multiplier_Maximum : constant := 499;  -- 0 .. 499  correspond to values 0.01 .. 5.00

  -- Slider Frequencies
  Shadows_Frequency    : constant := 100;
  Midtones_Frequency   : constant := 100;
  Highlights_Frequency : constant := 1000;
  Amount_Frequency     : constant := 25;
  Multiplier_Frequency : constant := 50;

  -- Slider Page Steps
  Shadows_Page_Step    : constant := 5;   -- 0.00005
  Midtones_Page_Step   : constant := 5;   -- 0.00005
  Highlights_Page_Step : constant := 100; -- 0.01000
  Amount_Page_Step     : constant := 5;   -- 0.05
  Multiplier_Page_Step : constant := 10;  -- 0.10

  Picture_Window : Gui.Detached_Window;
  Sliders        : Gui.Group;


  function Tone_At (Position : Natural) return Units.Tone is
    use type Units.Tone;
  begin
    return Units.Tone(Units.Tone'delta) * Position;
  end Tone_At;


  function Midtone_At (Position : Natural) return Units.Tone is
  begin
    return Tone_At (Position + 1);
  end Midtone_At;


  function Highlights_At (Position : Natural) return Units.Tone is
  begin
    return Tone_At ((Position + 1) * 10);
  end Highlights_At;


  function Amount_At (Position : Natural) return Units.Saturation_Amount is
    use type Units.Saturation_Amount;
  begin
    return Units.Saturation_Amount(Units.Saturation_Amount'delta) * Position;
  end Amount_At;


  function Multiplier_At (Position : Natural) return Units.Saturation_Multiplier is
    use type Units.Saturation_Multiplier;
  begin
    return Units.Saturation_Multiplier(Units.Saturation_Multiplier'delta) * (Position + 1);
  end Multiplier_At;


  function Tone_Position (Value : Units.Tone) return Natural is
  begin
    return Natural (Value / Units.Tone'delta);
  end Tone_Position;

  function Midtones_Position (Value : Units.Tone) return Natural is
  begin
    return Tone_Position (Value) - 1;
  end Midtones_Position;


  function Highlights_Position (Value : Units.Tone) return Natural is
  begin
    return Tone_Position (Value) / 10 - 1;
  end Highlights_Position;

  function Amount_Position (Value : Units.Saturation_Amount) return Natural is
  begin
    return Natural (Value / Units.Saturation_Amount'delta);
  end Amount_Position;


  function Multiplier_Position (Value : Units.Saturation_Multiplier) return Natural is
  begin
    return Natural (Value / Units.Saturation_Multiplier'delta) - 1;
  end Multiplier_Position;


  procedure Update_Tone_Limits is
    Shadow_Position    : constant Natural := Gui.Get_Position (Shadows_Slider);
    Highlight_Position : constant Natural := Gui.Get_Position (Highlights_Slider);
  begin
    -- Highlights_At (P) = Tone_At ((P + 1) * 10).
    -- The strict inequality Shadows < Highlights must always hold.
    Gui.Define_Limits (Shadows_Slider,
                       Minimum => 0,
                       Maximum => Natural'min (Shadows_Maximum, (Highlight_Position + 1) * 10 - 1));
    Gui.Define_Limits (Highlights_Slider,
                       Minimum => Shadow_Position / 10,
                       Maximum => Highlights_Maximum);
  end Update_Tone_Limits;


  function Actual_Tones return Units.Tones is
  begin
    return (Shadows    => Tone_At (Gui.Get_Position (Shadows_Slider)),
            Midtones   => Midtone_At (Gui.Get_Position (Midtones_Slider)),
            Highlights => Highlights_At (Gui.Get_Position (Highlights_Slider)));
  end Actual_Tones;


  function Actual_Saturation return Units.Saturation is
  begin
    return (Amount     => Amount_At (Gui.Get_Position (Amount_Slider)),
            Multiplier => Multiplier_At (Gui.Get_Position (Multiplier_Slider)));
  end Actual_Saturation;


  procedure Apply (Tones : Units.Tones) is
  begin
    Gui.Set_Text (Shadows_Display, Text.Trimmed (Tones.Shadows'image));
    Gui.Set_Text (Midtones_Display, Text.Trimmed (Tones.Midtones'image));
    Gui.Set_Text (Highlights_Display, Text.Trimmed (Tones.Highlights'image));
    Renderer.Set (Tones);
  end Apply;


  procedure Apply (Saturation : Units.Saturation) is
  begin
    Gui.Set_Text (Amount_Display, Text.Trimmed (Saturation.Amount'image));
    Gui.Set_Text (Multiplier_Display, Text.Trimmed (Saturation.Multiplier'image));
    Renderer.Set (Saturation);
  end Apply;


  procedure Tones_Changed is
  begin
    Update_Tone_Limits;
    declare
      Tones : constant Units.Tones := Actual_Tones;
    begin
      Apply (Tones);
      Storage.Set (Tones);
    end;
  end Tones_Changed;


  procedure Saturation_Changed is
    Saturation : constant Units.Saturation := Actual_Saturation;
  begin
    Apply (Saturation);
    Storage.Set (Saturation);
  end Saturation_Changed;


  procedure Set_Enabled (Available : Boolean) is
  begin
    if Available then
      Gui.Enable (Sliders);
    else
      Gui.Disable (Sliders);
    end if;
  end Set_Enabled;


  procedure Exposure_Changed is
    Model    : constant Units.Camera_Model := The_Camera_Model;
    Selected : constant String := Gui.Contents_Of (Exposure_Box);
    Options  : constant Acquisition.Parameter.Camera_Options := Acquisition.Parameter.Options_For (Model);
  begin
    if Options.Exposure_Times /= null then
      for Item of Options.Exposure_Times.all loop
        if Item'image = Selected then
          Acquisition.Set (Item);
          Storage.Set (Item);
          return;
        end if;
      end loop;
    end if;
    raise Program_Error;
  end Exposure_Changed;


  procedure Sensitivity_Changed is
    Model    : constant Units.Camera_Model := The_Camera_Model;
    Selected : constant String := Gui.Contents_Of (Sensitivity_Box);
    Options  : constant Acquisition.Parameter.Camera_Options := Acquisition.Parameter.Options_For (Model);
  begin
    if Options.Sensitivities /= null then
      for Item of Options.Sensitivities.all loop
        if Item'image = Selected then
          Acquisition.Set (Item);
          Storage.Set (Item);
          return;
        end if;
      end loop;
    end if;
    raise Program_Error;
  end Sensitivity_Changed;


  procedure Define_Operation (Item : Operation) is

    procedure Enable_Operation (Title   : String;
                                Handler : Gui.Action_Routine) is
    begin
      Gui.Set_Action (Operation_Button, Handler);
      Enable (Operation_Button, Title);
    end Enable_Operation;


    procedure Show_Count (Value : String := "") is
    begin
      if not Gui.Is_Hidden (Progress_Group) then
        Gui.Report_Progress (Progress_Bar, Extent => 0);
        Gui.Hide (Progress_Group);
        Gui.Show (Count_Group);
      end if;
      Gui.Set_Text (Count_Box, Value);
    end Show_Count;


    procedure Show_Progress (Total : Units.Picture_Count) is
    begin
      Gui.Define_Range (Progress_Bar, Extent => Natural(Total));
      Gui.Report_Progress (Progress_Bar, Extent => 0);
      if Gui.Is_Hidden (Progress_Group) then
        Gui.Hide (Count_Group);
        Gui.Show (Progress_Group);
      end if;
    end Show_Progress;

  begin -- Define_Operation
    if Item = The_Operation then
      return;
    end if;
    The_Operation := Item;
    The_Displayed_Count := 0;
    case Item is
    when Disabled =>
      Disable (Operation_Button);
      Gui.Set_Action (Operation_Button, No_Operation'access);
      Show_Count;
    when Take_Flats =>
      Show_Count;
      Enable_Operation ("Take Flats", Perform_Take_Flats'access);
    when Take_Darks =>
      Show_Count;
      Enable_Operation ("Take Darks", Perform_Take_Darks'access);
    when View =>
      Show_Count;
      Enable_Operation ("View", Perform_View'access);
    when Taking_Flats =>
      Show_Progress (Acquisition.Parameter.Number_Of_Flats);
      Enable_Operation ("End", Perform_End_Taking'access);
    when Taking_Darks =>
      Show_Progress (Acquisition.Parameter.Number_Of_Darks);
      Enable_Operation ("End", Perform_End_Taking'access);
    when Viewing =>
      Show_Count;
      Enable_Operation ("End", Perform_End_Taking'access);
    end case;
  end Define_Operation;


  procedure Set_Picture_Count (Count : Natural) is
  begin
    The_Picture_Count := Count;
  end Set_Picture_Count;


  procedure Update_Progress is
    Count : constant Natural := The_Picture_Count;
  begin
    if Count /= The_Displayed_Count then
      case The_Operation is
      when Taking_Flats | Taking_Darks =>
        Gui.Report_Progress (Progress_Bar, Extent => Count);
      when Viewing =>
        Gui.Set_Text (Count_Box, (if Count = 0 then "" else "Sent: " & Text.Trimmed (Count'image)));
      when others =>
        return;
      end case;
      The_Displayed_Count := Count;
    end if;
  end Update_Progress;


  procedure Define (Group : Gui.Group) is

    Name_Amount       : constant String := Lexicon.Image_Of (Lexicon.Amount);
    Name_Camera       : constant String := Lexicon.Image_Of (Lexicon.Camera);
    Name_Exposure     : constant String := Lexicon.Image_Of (Lexicon.Exposure);
    Name_Focal_Factor : constant String := Lexicon.Image_Of (Lexicon.Focal_Factor);
    Name_Highlights   : constant String := Lexicon.Image_Of (Lexicon.Highlights);
    Name_Midtones     : constant String := Lexicon.Image_Of (Lexicon.Midtones);
    Name_Multiplier   : constant String := Lexicon.Image_Of (Lexicon.Multiplier);
    Name_Saturation   : constant String := Lexicon.Image_Of (Lexicon.Saturation);
    Name_Sensitivity  : constant String := Lexicon.Image_Of (Lexicon.Sensitivity);
    Name_Shadows      : constant String := Lexicon.Image_Of (Lexicon.Shadows);
    Name_Target       : constant String := Lexicon.Image_Of (Lexicon.Target);
    Name_Telescope    : constant String := Lexicon.Image_Of (Lexicon.Telescope);
    Name_Tones        : constant String := Lexicon.Image_Of (Lexicon.Tones);

    Operation_Group : constant Gui.Group := Gui.Create (Group, Gui.Horizontal, Equal_Cells => False);
    Button          : constant Gui.Button := Gui.Create (Operation_Group, "Take Darks", No_Operation'access);
    Indicator_Group : constant Gui.Group := Gui.Create (Operation_Group, Gui.Vertical, Expand => Gui.Single);

    Target_Row : constant Gui.Group := Gui.Create (Group, Gui.Horizontal, Equal_Cells => False);

    Sliders_Group : constant Gui.Group := Gui.Create (Group, Gui.Vertical,
                                                      Expand      => Gui.Single,
                                                      Equal_Cells => True);

    Tones_Group      : constant Gui.Group := Gui.Create (Sliders_Group, Gui.Horizontal, Name_Tones);
    Saturation_Group : constant Gui.Group := Gui.Create (Sliders_Group, Gui.Horizontal, Name_Saturation);

    Acquisition_Group : constant Gui.Group := Gui.Create (Group, Gui.Vertical);

    procedure Create (Parent       : Gui.Group;
                      Slider       : out Gui.Track_Bar;
                      Display      : out Gui.Value_Box;
                      Slider_Name  : String;
                      Initial_Text : String;
                      Positions    : Positive;
                      Frequency    : Positive;
                      Page_Step    : Positive;
                      Changed      : Gui.Action_Routine := null) is

      Column : constant Gui.Group := Gui.Create (Parent, Gui.Vertical, Equal_Cells => False);

    begin
      Gui.Create_Label (Column, Slider_Name);
      Slider := Gui.Create (Column, Gui.Vertical, Changed);
      Display := Gui.Create (Column, Initial_Text  => Initial_Text,
                                     Minimum_Width => 1,
                                     Expand        => False,
                                     Compact       => True);
      Gui.Define_Range (Slider, Positions);
      Gui.Define_Page_Step (Slider, Page_Step);
      Gui.Define_Tic_Frequency (Slider, Frequency);
    end Create;

  begin -- Define
    Operation_Button := Button;
    Gui.Create_Label (Target_Row, Name_Target);
    Tracked_Target_Box := Gui.Create (Target_Row);
    Progress_Group := Gui.Create (Indicator_Group, Gui.Horizontal);
    Progress_Bar := Gui.Create (Progress_Group);
    Count_Group := Gui.Create (Indicator_Group, Gui.Horizontal);
    Count_Box := Gui.Create (Count_Group, Minimum_Width => 100);
    Gui.Hide (Progress_Group);
    Disable (Operation_Button);

    Sliders := Sliders_Group;
    Acquisition_Controls := Acquisition_Group;
    Create (Tones_Group, Shadows_Slider, Shadows_Display, Name_Shadows, "0.00000",
            Positions => Shadows_Maximum,
            Frequency => Shadows_Frequency,
            Page_Step => Shadows_Page_Step,
            Changed   => Tones_Changed'access);
    Create (Tones_Group, Midtones_Slider, Midtones_Display, Name_Midtones, "0.00000",
            Positions => Midtones_Maximum,
            Frequency => Midtones_Frequency,
            Page_Step => Midtones_Page_Step,
            Changed   => Tones_Changed'access);
    Create (Tones_Group, Highlights_Slider, Highlights_Display, Name_Highlights, "0.00000",
            Positions => Highlights_Maximum,
            Frequency => Highlights_Frequency,
            Page_Step => Highlights_Page_Step,
            Changed   => Tones_Changed'access);

    Create (Saturation_Group, Amount_Slider, Amount_Display, Name_Amount, "0.00",
            Positions => Amount_Maximum,
            Frequency => Amount_Frequency,
            Page_Step => Amount_Page_Step,
            Changed   => Saturation_Changed'access);
    Create (Saturation_Group, Multiplier_Slider, Multiplier_Display, Name_Multiplier, "0.00",
            Positions => Multiplier_Maximum,
            Frequency => Multiplier_Frequency,
            Page_Step => Multiplier_Page_Step,
            Changed   => Saturation_Changed'access);

    Set (Units.Default_Tones);
    Set (Units.Default_Saturation);

    Exposure_Box := Gui.Create (Acquisition_Group, Name_Exposure, Exposure_Changed'access, Style => [others => False]);
    Sensitivity_Box := Gui.Create (Acquisition_Group, Name_Sensitivity, Sensitivity_Changed'access,
                                   Style => [others => False]);

    Telescope_Name := Gui.Create (Group, Name_Telescope);
    Camera_Name := Gui.Create (Group, Name_Camera);
    Focal_Factor_Box := Gui.Create (Group, Name_Focal_Factor);

    Gui.Disable (Acquisition_Controls);
    Set_Enabled (False);
    Renderer.Define (Set_Enabled'access);

    Picture_Window := Gui.Create ("SkyTracker Live");
    Feeder.Define_Picture_Count_Handler (Set_Picture_Count'access);
    Receiver.Define_Plate_Handler (Acquisition.Received'access);
  end Define;


  procedure Set (Tones : Units.Tones) is
  begin
    -- Allow either slider to be positioned before reapplying coupled limits.
    Gui.Define_Limits (Shadows_Slider, Minimum => 0, Maximum => Shadows_Maximum);
    Gui.Define_Limits (Highlights_Slider, Minimum => 0, Maximum => Highlights_Maximum);
    Gui.Set_Position (Shadows_Slider, Tone_Position (Tones.Shadows));
    Gui.Set_Position (Midtones_Slider, Midtones_Position (Tones.Midtones));
    Gui.Set_Position (Highlights_Slider, Highlights_Position (Tones.Highlights));
    Update_Tone_Limits;
    Apply (Actual_Tones);
  end Set;


  procedure Set (Saturation : Units.Saturation) is
  begin
    Gui.Set_Position (Amount_Slider, Amount_Position (Saturation.Amount));
    Gui.Set_Position (Multiplier_Slider, Multiplier_Position (Saturation.Multiplier));
    Apply (Actual_Saturation);
  end Set;


  procedure Set (Item : Exposure.Item) is
  begin
    Gui.Select_Text (Exposure_Box, Item'image);
    Acquisition.Set (Item);
  end Set;


  procedure Set (Item : Sensitivity.Item) is
  begin
    Gui.Select_Text (Sensitivity_Box, Item'image);
    Acquisition.Set (Item);
  end Set;


  procedure Show (Telescope_Model : Units.Telescope_Model) is
  begin
    Gui.Set_Text (Telescope_Name, Units.Image_Of (Telescope_Model));
  end Show;


  procedure Show_Parameters is
    Parameters : constant Acquisition.Camera_Settings := Acquisition.Selected_Settings;
  begin
    Gui.Select_Text (Exposure_Box, Parameters.Exposure_Time'image);
    Gui.Select_Text (Sensitivity_Box, Parameters.Sensitivity_Value'image);
  end Show_Parameters;


  procedure Show (Camera_Model : Units.Camera_Model) is
    Options : constant Acquisition.Parameter.Camera_Options := Acquisition.Parameter.Options_For (Camera_Model);
    use type Units.Camera_Model;
  begin
    if Camera_Model /= The_Camera_Model then
      Gui.Disable (Acquisition_Controls);
      The_Camera_Model := Camera_Model;
      Gui.Set_Text (Camera_Name, Units.Image_Of (Camera_Model));
      Gui.Clear_Contents_Of (Exposure_Box);
      Gui.Clear_Contents_Of (Sensitivity_Box);
      if Options.Exposure_Times /= null then
        for Item of Options.Exposure_Times.all loop
          Gui.Add_Text (Exposure_Box, Item'image);
        end loop;
        Gui.Select_First (Exposure_Box);
      end if;
      if Options.Sensitivities /= null then
        for Item of Options.Sensitivities.all loop
          Gui.Add_Text (Sensitivity_Box, Item'image);
        end loop;
        Gui.Select_First (Sensitivity_Box);
      end if;
    end if;
  end Show;


  procedure Show (Lens_Multiplier : Units.Lens_Multiplier) is
  begin
    Gui.Set_Text (Focal_Factor_Box, Units.Image_Of (Lens_Multiplier));
  end Show;


  procedure Refresh_Calibration is
  begin
    Calibration_Checked := False;
  end Refresh_Calibration;


  procedure Define_Target (Target : Name.Id) is
  begin
    Renderer.Abort_Sequence;
    Storage.Define (Target);
    Acquisition.Define ((Exposure_Time     => Storage.Camera_Exposure,
                         Sensitivity_Value => Storage.Camera_Sensitivity));
    Show (Camera.Actual_Model);
    Show_Parameters;
    Set (Storage.Picture_Tones);
    Set (Storage.Picture_Saturation);
    The_Parameter_Target := Target;
    Refresh_Calibration;
  end Define_Target;


  procedure Update (Acquisition_Enabled : Boolean;
                    Taking_Enabled      : Boolean := False;
                    Active_Operation    : Operation := Disabled) is

    procedure Clear_Optics is
    begin
      Gui.Set_Text (Telescope_Name, "");
      Gui.Set_Text (Focal_Factor_Box, "");
    end Clear_Optics;


    procedure Check_Calibration (Telescope_Model : Units.Telescope_Model;
                                 Lens_Multiplier : Units.Lens_Multiplier) is
    begin
      if Active_Operation in Taking_Flats | Taking_Darks | Viewing then
        return;
      end if;
      if Taking_Enabled and then Telescope_Model not in Units.Unknown then
        declare
          Parameters : constant Calibration_Parameters := (Telescope_Model, Lens_Multiplier, The_Camera_Model,
                                                           Acquisition.Selected_Settings);
        begin
          if not Calibration_Checked or else Parameters /= The_Calibration_Parameters then
            The_Calibration_Parameters := Parameters;
            Calibration_Checked := True;
            Define_Operation (case Feeder.Calibration_Status (Parameters.Telescope_Model,
                                                              Parameters.Lens_Multiplier,
                                                              Parameters.Camera_Model,
                                                              Parameters.Camera_Settings) is
                              when Feeder.Flats_Required => Take_Flats,
                              when Feeder.Darks_Required => Take_Darks,
                              when Feeder.Ready          => View);
          end if;
        exception
        when Feeder.Server_Not_Connected | Feeder.Server_Request_Rejected | Feeder.Server_Failed =>
          Define_Operation (Disabled);
        end;
      else
        Refresh_Calibration;
        Define_Operation (Disabled);
      end if;
    end Check_Calibration;


    procedure Optics_Not_Available is
    begin
      Clear_Optics;
      Refresh_Calibration;
      if Active_Operation not in Taking_Flats | Taking_Darks | Viewing then
        Define_Operation (Disabled);
      end if;
    end Optics_Not_Available;

  begin -- Update
    Gui.Set_Text (Tracked_Target_Box, (if Name.Is_Known (The_Parameter_Target)
                                      then Name.Image_Of (The_Parameter_Target) else ""));
    if Active_Operation in Taking_Flats | Taking_Darks | Viewing then
      Refresh_Calibration;
      Define_Operation (Active_Operation);
      Update_Progress;
    else
      Show (Camera.Actual_Model);
    end if;
    declare
      Enabled : constant Boolean := Acquisition_Enabled and then Name.Is_Known (The_Parameter_Target);
    begin
      if Enabled /= Gui.Is_Enabled (Acquisition_Controls) then
        if Enabled then
          Show_Parameters;
          Gui.Enable (Acquisition_Controls);
        else
          Gui.Disable (Acquisition_Controls);
        end if;
      end if;
    end;
    if Stellarium.Has_Remote_Control then
      declare
        Telescope_Model : Units.Telescope_Model;
        Lens_Multiplier : Units.Lens_Multiplier;
      begin
        Telescope_Model := Stellarium.Telescope_Model;
        Lens_Multiplier := Stellarium.Lens_Multiplier;
        Show (Telescope_Model);
        Show (Lens_Multiplier);
        Check_Calibration (Telescope_Model, Lens_Multiplier);
      exception
      when Stellarium.Operation_Failed =>
        Optics_Not_Available;
      end;
    else
      Optics_Not_Available;
    end if;
  end Update;


  procedure Show_Picture (Data      : Ada.Streams.Stream_Element_Array;
                          Sequence  : Units.Sequence_Number;
                          Processed : Boolean) is
  begin
    if Renderer.Is_Current (Sequence) then
      Gui.Show (Picture_Window, Data);
      if Processed then
        Renderer.Set_Received (Sequence);
      end if;
    end if;
  end Show_Picture;

end User.Viewer;
