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

with Camera;
with Stellarium;
with Traces;

package body Storage is

  package Log is new Traces ("Storage");

  procedure Define (Target : Name.Id) is
  begin
    Log.Write ("Define Target: " & Name.Image_Of (Target) &
               " - Camera: " & Camera.Model_Image &
               " - Telescope: " & Stellarium.Telescope_Name &
               " - Lens_Multiplier:" & Stellarium.Lens_Multiplier'image);
  end Define;


  function Camera_Exposure return Exposure.Item is (Exposure.Value ("10"));

  function Camera_Sensitivity return Sensitivity.Item is (Sensitivity.Value ("1600"));

  function Picture_Saturation return Units.Saturation is ((Amount     => 0.6,
                                                           Multiplier => 0.7));

  function Picture_Tones return Units.Tones is ((Shadows    => 0.00021,
                                                 Midtones   => 0.00023,
                                                 Highlights => 0.5));

  procedure Set (Item : Exposure.Item) is
  begin
    Log.Write ("Set Exposure: " & Item'image);
  end Set;


  procedure Set (Item : Sensitivity.Item) is
  begin
    Log.Write ("Set Sensitivity: " & Item'image);
  end Set;


  procedure Set (Saturation : Units.Saturation)is
  begin
    Log.Write ("Set Saturation: " & Saturation'image);
  end Set;


  procedure Set (Tones : Units.Tones)is
  begin
    Log.Write ("Set Tones: " & Tones'image);
  end Set;

end Storage;
