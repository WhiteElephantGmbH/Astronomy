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

package Url_Names is

  ----------------
  -- Stellarium --
  ----------------
  Id     : constant String := "id";
  Mode   : constant String := "mode";
  Target : constant String := "target";
  Value  : constant String := "value";

  -----------------------------------
  -- Shared SkyTracker / SkyServer --
  -----------------------------------
  Camera_Model    : constant String := "camera";
  Telescope_Model : constant String := "telescope";
  Exposure        : constant String := "exposure";
  Sensitivity     : constant String := "sensitivity";
  Flats           : constant String := "flats";

  Sequence : constant String := "sequence";
  Ra       : constant String := "ra";
  Dec      : constant String := "dec";

  -----------------------------
  -- SkyTracker to SkyServer --
  -----------------------------

  -- Calibration_Status (Camera_Model, Exposure, Sensitivity, Flats)
  Calibration_Status : constant String := "/calibration_status";

  -- New_Darks
  New_Darks  : constant String := "/new_darks";
  Dark_Limit : constant String := "dark_limit";

  -- New_Flats
  New_Flats : constant String := "/new_flats";

  -- Store
  Store_Darks : constant String := "/store_darks";
  Store_Flats : constant String := "/store_flats";

  -- Rendering_Parameters (Sequence, Shadows, Midtones, Highlights, Amount, Multiplier)
  Rendering_Parameters : constant String := "/rendering_parameters";
  Shadows              : constant String := "shadows";
  Midtones             : constant String := "midtones";
  Highlights           : constant String := "highlights";
  Amount               : constant String := "amount";
  Multiplier           : constant String := "multiplier";

  -- Light_Parameters
  Light_Parameters : constant String := "/ligth_parameters";
  Pixel_Size       : constant String := "pixel";
  Focal_Length     : constant String := "focal";
  Receiver_Port    : constant String := "receiver_port";

  -- Picture
  Picture : constant String := "/picture";
  Stop    : constant String := "/stop";

  -----------------------------
  -- SkyServer to SkyTracker --
  -----------------------------

  -- Plate_Solution
  Plate_Solution : constant String := "/plate_solution";
  Index          : constant String := "index";
  Rotation       : constant String := "rotation";

  -- Image
  Image     : constant String := "/image";
  Processed : constant String := "processed";

  -- Response messages

  Response_Calibration_Available : constant String := "OK";
  Response_Flat_Not_Available    : constant String := "Master flat not available.";
  Response_Dark_Not_Available    : constant String := "Master dark not available.";
  Response_Camera_Not_Covered    : constant String := "Camera not covered.";

end Url_Names;
