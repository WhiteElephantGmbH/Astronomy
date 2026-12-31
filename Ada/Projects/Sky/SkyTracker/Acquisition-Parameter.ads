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

with Angle;
with Configuration;
with Network;

package Acquisition.Parameter is

  procedure Define (Handle : Configuration.File_Handle);

  procedure Defaults (Put    : access procedure (Item : String);
                      Camera : Units.Known_Camera_Model);

  function Processor_Address return Network.Ip_Address;

  function Processor_Port return Network.Port_Number;

  function Receiver_Port return Network.Port_Number;

  function Number_Of_Darks return Units.Picture_Count;

  function Number_Of_Flats return Units.Picture_Count;

  function Default_Exposure (Camera : Units.Camera_Model) return Exposure.Item;

  function Default_Sensitivity (Camera : Units.Camera_Model) return Sensitivity.Item;

  function Centering_Limit return Angle.Degrees;

  type Camera_Options is record
    Exposure_Times : access Exposure.List;
    Sensitivities  : access Sensitivity.List;
    Dark_Limit     : Units.Dark_Level := Units.Dark_Level'last;
    Flats          : Camera_Settings := (Exposure.Value ("1/15"), Sensitivity.Value ("1600"));
  end record;

  function Options_For (Model : Units.Camera_Model) return Camera_Options;

  function Is_Configured (Model : Units.Camera_Model) return Boolean;

end Acquisition.Parameter;
