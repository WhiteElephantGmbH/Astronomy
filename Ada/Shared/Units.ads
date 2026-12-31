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

with Angle, Text;

package Units is

  type Camera_Model is (Unknown_Camera, Canon_Eos_60D, Canon_Eos_6D, QHY268C, QHY600C);

  subtype Canon_Model is Camera_Model range Canon_Eos_60D .. Canon_Eos_6D;
  subtype QHY_Model   is Camera_Model range QHY268C .. QHY600C;

  subtype Known_Camera_Model is Camera_Model range Camera_Model'succ(Camera_Model'first) .. Camera_Model'last;

  function Image_Of (Model : Camera_Model) return String is (
    case Model is
    when Unknown_Camera => "",
    when Canon_Eos_60D  => "Canon Eos 60D",
    when Canon_Eos_6D   => "Canon Eos 6D",
    when QHY268C        => "QHY268C",
    when QHY600C        => "QHY600C");

  function Extension (Item : Camera_Model) return String is (
    case Item is
    when Unknown_Camera => "",
    when Canon_Model    => "cr2",
    when QHY_Model      => "fits");

  type Telescope_Kind is (Cdk, Hps);

  type Telescope_Model is (Unknown, Celestron_C11, CDK_700, RASA_11, T86SDQ);

  function Image_Of (Model : Telescope_Model) return String is (
    case Model is
    when Unknown       => "",
    when Celestron_C11 => "Celestron C11",
    when CDK_700       => "CDK 700",
    when RASA_11       => "RASA 11",
    when T86SDQ        => "T86SDQ");

   type M3_Position is (Unknown, Between, Ocular, Camera);

  subtype M3_Place is M3_Position range Ocular .. Camera;

  Celsius_Delta : constant := 0.1;
  type Celsius is delta  Celsius_Delta range -273.2 .. 999.9 with Small => Celsius_Delta;

  Hectopascal_Delta : constant := 0.1;
  type Hectopascal is delta Hectopascal_Delta range 0000.0 .. 9999.9 with Small => Hectopascal_Delta;

  Picture_Number_Count : constant := 4;
  type Picture_Number is range 1 .. 10**Picture_Number_Count - 1;

  subtype Picture_Count is Picture_Number range 1 .. 99;

  F_L_Delta : constant := 0.1;
  type Focal_Length is delta F_L_Delta range F_L_Delta .. 10_000.0 - F_L_Delta with Small => F_L_Delta;

  P_S_Delta : constant := 0.01; -- um
  type Pixel_Size is delta P_S_Delta range P_S_Delta .. 100.0 - P_S_Delta with Small => P_S_Delta;

  type Pixel_Count is range 1 .. 10**5 - 1;

  type Chip_Resolution is record
    X : Pixel_Count;
    Y : Pixel_Count;
  end record;

  subtype Pixel_Binning is Pixel_Count range 1 .. 16;

  type Chip_Binning is record
    X : Pixel_Binning;
    Y : Pixel_Binning;
  end record;

  C_S_Delta : constant := 0.1; -- mm
  type Chip_Size is delta C_S_Delta range C_S_Delta .. 100.0 - C_S_Delta with Small => C_S_Delta;

  type Chip_Dimension is record
    X : Chip_Size;
    Y : Chip_Size;
  end record;

  subtype Field_Of_View is Angle.Degrees range 0.001 .. 180.0;

  type Picture_Field is record
    Width  : Field_Of_View;
    Height : Field_Of_View;
  end record;

  Rotation_Delta : constant := 0.000_001;
  type Rotation is delta Rotation_Delta range -360.0 .. 360.0 with Small => Rotation_Delta;

  type Plate_Information is record
    Ra       : Angle.Degrees := 0.0;
    Dec      : Angle.Degrees := 0.0;
    Rotation : Units.Rotation := 0.0; -- ASTAP convention, without Stellarium's adjustment
  end record;

  L_M_Delta : constant := 0.01;
  type Lens_Multiplier is delta L_M_Delta range L_M_Delta .. 10.0 - L_M_Delta with Small => L_M_Delta;

  function Image_Of (Value : Lens_Multiplier) return String;

  type Sequence_Number is new Natural;

  S_M_Delta : constant := 0.01;
  type Saturation_Amount     is delta S_M_Delta range 0.0 .. 1.0 with Small => S_M_Delta;
  type Saturation_Multiplier is delta S_M_Delta range S_M_Delta .. 100.0 - S_M_Delta with Small => S_M_Delta;

  type Saturation is record
    Amount     : Saturation_Amount;
    Multiplier : Saturation_Multiplier;
  end record;

  Default_Saturation : constant Saturation := (Amount     => 0.9,
                                               Multiplier => 1.0);

  function Image_Of (Item : Saturation) return String;

  Tone_Delta : constant := 0.00001;
  type Tone is delta Tone_Delta range 0.0 .. 1.0 with Small => Tone_Delta;

  type Dark_Level is new Tone;

  type Tones is record
    Shadows    : Tone;
    Midtones   : Tone;
    Highlights : Tone;
  end record with Dynamic_Predicate =>
    Tones.Shadows < Tones.Highlights
    and Tones.Midtones > 0.0
    and Tones.Midtones < 1.0;

  Default_Tones : constant Tones := (Shadows    => 0.00016,
                                     Midtones   => 0.00018,
                                     Highlights => 1.0);

  function Image_Of (Item : Tones) return String;

  type Rendering is record
    Seq : Sequence_Number := 0;
    Sat : Saturation := Default_Saturation;
    Ton : Tones := Default_Tones;
  end record;

  function "&" (Left  : String;
                Right : Focal_Length) return String is (Left & Text.Trimmed(Right'image));

  function "&" (Left  : String;
                Right : Pixel_Size) return String is (Left & Text.Trimmed(Right'image));

  function "&" (Left  : String;
                Right : Saturation_Amount) return String is (Left & Text.Trimmed(Right'image));

  function "&" (Left  : String;
                Right : Saturation_Multiplier) return String is (Left & Text.Trimmed(Right'image));

  function "&" (Left  : String;
                Right : Tone) return String is (Left & Text.Trimmed(Right'image));

-- types used in Stellarium

  type Solar_Elevation is range -90 .. 90;

  type Solar_Elevation_Range is record
    Minimum, Maximum : Solar_Elevation := 0;
  end record
  with Dynamic_Predicate => Minimum <= Maximum;

  Time_Delta        : constant := 0.0001;
  Time_Offset_Limit : constant := 10.0 - Time_Delta;

  type Time_Offset is delta Time_Delta range -Time_Offset_Limit .. Time_Offset_Limit with Small => Time_Delta;

  function Image_Of (Value : Time_Offset) return String; -- in milliseconds

  procedure Define_Simulation (Flag : Boolean);

  function Is_Simulation return Boolean;

end Units;
