-- *********************************************************************************************************************
-- *                           (c) 2024 .. 2026 by White Elephant GmbH, Schaffhausen, Switzerland                      *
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

with Configuration;
with Os.System;

package Picture.Parameter is

  Temp_Filename : constant String := Os.System.Temp_Path & "SkyTracker_Capture";

  procedure Define (Handle : Configuration.File_Handle);

  subtype Dark_Level is Long_Float range 0.0 .. 1.0;

  type Camera_Options is record
    Exposure_Times : access Exposure.List;
    Sensitivities  : access Sensitivity.List;
    Dark_Limit     : Dark_Level := Dark_Level'last;
  end record;

  function Options_For (Model : Units.Camera_Model) return Camera_Options;

  function Number_Of_Darks return Units.Picture_Count;

  function Number_Of_Flats return Units.Picture_Count;

  procedure Defaults (Put          : access procedure (Item : String);
                      Default_Name : String := Temp_Filename);

end Picture.Parameter;
