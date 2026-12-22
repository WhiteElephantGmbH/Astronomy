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
with Fits;
with Sensitivity;
with Units;

package User.Viewer is

  procedure Define (Group : Gui.Group);

  type Operation is (Disabled, Take_Flats, Take_Darks, View, Taking_Flats, Taking_Darks, Viewing);

  procedure Define_Operation (Item : Operation);
  -- Selects the displayed operation.

  procedure Refresh_Calibration;

  procedure Update (Acquisition_Enabled : Boolean;
                    Taking_Enabled      : Boolean := False;
                    Active_Operation    : Operation := Disabled);

  procedure Set (Tones : Units.Tones);

  procedure Set (Saturation : Units.Saturation);

  procedure Set (Item : Exposure.Item);

  procedure Set (Item : Sensitivity.Item);

  procedure Show (Telescope_Model : Units.Telescope_Model);

  procedure Show (Camera_Model : Units.Camera_Model);

  procedure Show (Lens_Multiplier : Units.Lens_Multiplier);

  procedure Show_Picture (Data        : Ada.Streams.Stream_Element_Array;
                          Sequence    : Units.Sequence_Number;
                          Processed   : Boolean;
                          Information : Fits.Plate_Information);

end User.Viewer;
