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

with Lexicon;

package body User.Viewer is

  Telescope_Name : Gui.Value_Box;
  Camera_Name    : Gui.Value_Box;
  Lens_Name      : Gui.Value_Box;

  Exposure_Box    : Gui.Plain_Combo_Box;
  Sensitivity_Box : Gui.Plain_Combo_Box;

  Shadows_Slider    : Gui.Track_Bar;
  Midtones_Slider   : Gui.Track_Bar;
  Highlights_Slider : Gui.Track_Bar;
  Amount_Slider     : Gui.Track_Bar;
  Multiplier_Slider : Gui.Track_Bar;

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

  Picture_Window : Gui.Detached_Window;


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


  procedure Define (Group : Gui.Group) is

    Name_Amount      : constant String := Lexicon.Image_Of (Lexicon.Amount);
    Name_Camera      : constant String := Lexicon.Image_Of (Lexicon.Camera);
    Name_Exposure    : constant String := Lexicon.Image_Of (Lexicon.Exposure);
    Name_Highlights  : constant String := Lexicon.Image_Of (Lexicon.Highlights);
    Name_Lens        : constant String := Lexicon.Image_Of (Lexicon.Lens);
    Name_Midtones    : constant String := Lexicon.Image_Of (Lexicon.Midtones);
    Name_Multiplier  : constant String := Lexicon.Image_Of (Lexicon.Multiplier);
    Name_Saturation  : constant String := Lexicon.Image_Of (Lexicon.Saturation);
    Name_Sensitivity : constant String := Lexicon.Image_Of (Lexicon.Sensitivity);
    Name_Shadows     : constant String := Lexicon.Image_Of (Lexicon.Shadows);
    Name_Telescope   : constant String := Lexicon.Image_Of (Lexicon.Telescope);
    Name_Tones       : constant String := Lexicon.Image_Of (Lexicon.Tones);

    Sliders_Group : constant Gui.Group := Gui.Create (Group, Gui.Vertical, Expand => Gui.Single,
                                                      Equal_Cells => True);

    Tones_Group      : constant Gui.Group := Gui.Create (Sliders_Group, Gui.Horizontal, Name_Tones);
    Saturation_Group : constant Gui.Group := Gui.Create (Sliders_Group, Gui.Horizontal, Name_Saturation);

    Acquisition_Group : constant Gui.Group := Gui.Create (Group, Gui.Vertical);

    procedure Create (Parent      : Gui.Group;
                      Slider      : out Gui.Track_Bar;
                      Slider_Name : String;
                      Positions   : Positive;
                      Frequency   : Positive;
                      Changed     : Gui.Action_Routine := null) is

      Column : constant Gui.Group := Gui.Create (Parent, Gui.Vertical, Equal_Cells => False);

    begin
      Gui.Create_Label (Column, Slider_Name);
      Slider := Gui.Create (Column, Gui.Vertical, Changed);
      Gui.Define_Range (Slider, Positions);
      Gui.Define_Tic_Frequency (Slider, Frequency);
    end Create;

  begin -- Define
    Create (Tones_Group, Shadows_Slider, Name_Shadows,
            Positions => Shadows_Maximum,
            Frequency => Shadows_Frequency,
            Changed   => Update_Tone_Limits'access);
    Create (Tones_Group, Midtones_Slider, Name_Midtones,
            Positions => Midtones_Maximum,
            Frequency => Midtones_Frequency);
    Create (Tones_Group, Highlights_Slider, Name_Highlights,
            Positions => Highlights_Maximum,
            Frequency => Highlights_Frequency,
            Changed   => Update_Tone_Limits'access);

    Create (Saturation_Group, Amount_Slider, Name_Amount,
            Positions => Amount_Maximum,
            Frequency => Amount_Frequency);
    Create (Saturation_Group, Multiplier_Slider, Name_Multiplier,
            Positions => Multiplier_Maximum,
            Frequency => Multiplier_Frequency);

    Set (Tones => (Shadows    => 0.00016,
                   Midtones   => 0.00018,
                   Highlights => 1.0));

    Set (Saturation => (Amount     => 0.9,
                        Multiplier => 1.0));

    Exposure_Box := Gui.Create (Acquisition_Group, Name_Exposure, Style => [others => False]);
    for The_Exposure of Exposure_List loop
      Gui.Add_Text (Exposure_Box, The_Exposure);
    end loop;

    Sensitivity_Box := Gui.Create (Acquisition_Group, Name_Sensitivity, Style => [others => False]);
    for The_Sensitivity of Sensitivity_List loop
      Gui.Add_Text (Sensitivity_Box, The_Sensitivity);
    end loop;

    Telescope_Name := Gui.Create (Group, Name_Telescope);
    Camera_Name := Gui.Create (Group, Name_Camera);
    Lens_Name := Gui.Create (Group, Name_Lens);

    Picture_Window := Gui.Create ("SkyTracker Live");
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
  end Set;


  function Actual_Tones return Units.Tones is
  begin
    return (Shadows    => Tone_At (Gui.Get_Position (Shadows_Slider)),
            Midtones   => Midtone_At (Gui.Get_Position (Midtones_Slider)),
            Highlights => Highlights_At (Gui.Get_Position (Highlights_Slider)));
  end Actual_Tones;


  procedure Set (Saturation : Units.Saturation) is
  begin
    Gui.Set_Position (Amount_Slider, Amount_Position (Saturation.Amount));
    Gui.Set_Position (Multiplier_Slider, Multiplier_Position (Saturation.Multiplier));
  end Set;


  function Actual_Saturation return Units.Saturation is
  begin
    return (Amount     => Amount_At (Gui.Get_Position (Amount_Slider)),
            Multiplier => Multiplier_At (Gui.Get_Position (Multiplier_Slider)));
  end Actual_Saturation;


  procedure Set (Item : Exposure.Item) is
  begin
    Gui.Select_Text (Exposure_Box, Item'image);
  end Set;


  function Actual_Exposure return Exposure.Item is
  begin
    return Exposure.Value (Gui.Contents_Of (Exposure_Box));
  end Actual_Exposure;


  procedure Set (Item : Sensitivity.Item) is
  begin
    Gui.Select_Text (Sensitivity_Box, Item'image);
  end Set;


  function Actual_Sensitivity return Sensitivity.Item is
  begin
    return Sensitivity.Value (Gui.Contents_Of (Sensitivity_Box));
  end Actual_Sensitivity;


  procedure Show (Telescope_Model : Units.Telescope_Model) is
  begin
    Gui.Set_Text (Telescope_Name, Units.Image_Of (Telescope_Model));
  end Show;


  procedure Show (Camera_Model : Units.Camera_Model) is
  begin
    Gui.Set_Text (Camera_Name, Units.Image_Of (Camera_Model));
  end Show;


  procedure Show (Lens_Multiplier : Units.Lens_Multiplier) is
  begin
    Gui.Set_Text (Lens_Name, Units.Image_Of (Lens_Multiplier));
  end Show;


  procedure Show_Picture (Data : Ada.Streams.Stream_Element_Array) is
  begin
    Gui.Show (Picture_Window, Data);
  end Show_Picture;

end User.Viewer;
