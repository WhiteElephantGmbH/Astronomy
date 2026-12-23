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

with Units;

package Image is

  type Count is range 0 .. Units.Picture_Number'last;

  subtype Number is Count range 1 .. Count'last;

  procedure Set (Camera_Model : Units.Camera_Model);

  function Collector_Directory return String;

  function Collector_Filename (Index : Number) return String;

  function LIGHT_Filename (Index : Number) return String;

  function First_LIGHT_Filename return String;

  function Cover_Work_Directory return String;

  function Cover_Filename return String;

  function Darks_Work_Directory return String;

  function Flats_Work_Directory return String;

  function Cleared return Boolean;

  procedure Move (From : Number;
                  To   : Number);

  function Darks_Directory return String;

  function Flats_Directory return String;

  function Darks_Filename (Id : String) return String;

  function Flats_Filename (Id : String) return String;

  procedure Prepare_Light (Index : Number);

  function Raw_Directory return String;

  function Registration_Directory return String;

  function Stack_Directory return String;

  function Plate_Name return String;

  function Plate_Filename return String;

  procedure Preserve_Reference;

  procedure Prepare_Registration;

  function Moved_Registered_Light (Index : Number) return Boolean;

  function Reference_Filename return String;

  procedure Reset_Stack_Sequence;

  function Cleared_Incoming return Boolean;

  function Siril_Work_Directory return String;

  function Siril_LIGHT_Directory return String;

  function Picture_Name return String;

  function Fits_Name return String;

  function Fits_Filename return String;

  procedure Delete_Fits;

  function Jpeg_Filename return String;

  function Copied_Fits return Boolean;

  function Renderer_Work_Directory return String;

  function Renderer_Fits_Filename return String;

  function Renderer_Jpeg_Filename return String;

end Image;
