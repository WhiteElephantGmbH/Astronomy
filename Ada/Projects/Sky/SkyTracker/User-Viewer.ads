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

with Ada.Streams;
with Exposure;
with Picture;
with Sensitivity;
with Units;

private with Text;

package User.Viewer is

  procedure Define (Group : Gui.Group);

  procedure Set (Tones : Units.Tones);

  function Actual_Tones return Units.Tones;

  procedure Set (Saturation : Units.Saturation);

  function Actual_Saturation return Units.Saturation;

  procedure Set (Item : Exposure.Item);

  function Actual_Exposure return Exposure.Item;

  procedure Set (Item : Sensitivity.Item);

  function Actual_Sensitivity return Sensitivity.Item;

  procedure Show (Telescope_Model : Units.Telescope_Model);

  procedure Show (Camera_Model : Units.Camera_Model);

  procedure Show (Lens_Multiplier : Units.Lens_Multiplier);

  procedure Show_Picture (Data      : Ada.Streams.Stream_Element_Array;
                          Sequence  : Picture.Sequence_Number;
                          Processed : Boolean);

private

  -- initialized in User.Viewer.Parameter
  Exposure_List    : Text.List := ["10", "30"];
  Sensitivity_List : Text.List := ["1600", "6400"];

end User.Viewer;
