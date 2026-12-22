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

with Exposure;
with Image;
with Network;
with Sensitivity;
with Space;
with Text;
with Units;

package Processor is

  type Acquisition_Parameters is record
    Camera_Model      : Units.Known_Camera_Model;
    Exposure_Time     : Exposure.Item;
    Sensitivity_Value : Sensitivity.Item;
  end record;

  type Light_Parameters is record
    Target           : Space.Direction;
    Acquisition      : Acquisition_Parameters;
    Flats_Id         : Text.String;
    Pixel_Size       : Units.Pixel_Size;
    Focal_Length     : Units.Focal_Length;
    Receiver_Address : Network.Ip_Address;
    Receiver_Port    : Network.Port_Number;
    Rendering        : Units.Rendering;
  end record;

  procedure Start;

  function Darks_Available (Parameters     : Acquisition_Parameters;
                            Report_Missing : Boolean := True) return Boolean;

  function Flats_Available (Id             : String;
                            Report_Missing : Boolean := True) return Boolean;

  subtype Dark_Level is Long_Float range 0.0 .. 1.0;

  type Dark_Status is (Dark_Stopped, Dark_Accepted, Dark_Too_Bright);

  type Dark_Result is record
    Status : Dark_Status := Dark_Stopped;
    Level  : Dark_Level := 0.0;
  end record;

  function Check_First_Dark (Limit : Dark_Level) return Dark_Result;

  function Evaluate_Darks (Parameters : Acquisition_Parameters;
                           Count      : Image.Number;
                           Limit      : Dark_Level) return Dark_Result;

  procedure Evaluate_Flats (Filename : String);

  procedure New_Sequence (Parameters : Light_Parameters);

  procedure Set (Index : Image.Number);

  function Failed return Boolean;

  procedure Stop;

  procedure Shutdown;

end Processor;
