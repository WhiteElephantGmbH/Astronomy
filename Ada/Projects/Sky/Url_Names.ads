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

  Id : constant String := "id";

  New_Darks : constant String := "/new_darks";
  New_Flats : constant String := "/new_flats";

  Store_Darks : constant String := "/store_darks";
  Store_Flats : constant String := "/store_flats";

  Dark_Limit : constant String := "dark_limit";
  Flats      : constant String := "flats";
  Mode       : constant String := "mode";
  Target     : constant String := "target";
  Value      : constant String := "value";

  Calibration_Status : constant String := "/calibration_status";

  Light_Parameters : constant String := "/ligth_parameters";

  Ra  : constant String := "ra";
  Dec : constant String := "dec";

  Camera_Model : constant String := "camera";
  Exposure     : constant String := "exposure";
  Sensitivity  : constant String := "sensitivity";
  Pixel_Size   : constant String := "pixel";

  Telescope_Model : constant String := "telescope";
  Focal_Length    : constant String := "focal";

  Receiver_Port : constant String := "receiver_port";

  Response_Calibration_Available : constant String := "OK";
  Response_Flat_Not_Available    : constant String := "Master flat not available.";
  Response_Dark_Not_Available    : constant String := "Master dark not available.";
  Response_Camera_Not_Covered    : constant String := "Camera not covered.";

  Rendering_Parameters : constant String := "/rendering_parameters";

  Sequence   : constant String := "sequence";
  Processed  : constant String := "processed";
  Rotation   : constant String := "rotation";
  Shadows    : constant String := "shadows";
  Midtones   : constant String := "midtones";
  Highlights : constant String := "highlights";
  Amount     : constant String := "amount";
  Multiplier : constant String := "multiplier";

  Picture : constant String := "/picture";
  Image   : constant String := "/image";

  Stop : constant String := "/stop";

end Url_Names;
