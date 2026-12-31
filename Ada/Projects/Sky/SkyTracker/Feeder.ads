-- *********************************************************************************************************************
-- *                           (c) 2026 by White Elephant GmbH, Schaffhausen, Switzerland                              *
-- *                                               www.white-elephant.ch                                               *
-- *                                                                                                                   *
-- *    This program is free software; you can redistribute it and/or modify it under the terms of the GNU General     *
-- *    Public License as published by the Free Software Foundation; either version 2 of the License, or               *
-- *    (at your option) any later version.                                                                            *
-- *                                                                                                                   *
-- *    This program is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the     *
-- *    implied warranty of MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the GNU General Public License    *
-- *    for more details.                                                                                              *
-- *                                                                                                                   *
-- *    You should have received a copy of the GNU General Public License along with this program; if not, write to    *
-- *    the Free Software Foundation, Inc., 51 Franklin Street, Fifth Floor, Boston, MA 02110-1301 USA.                *
-- *********************************************************************************************************************
pragma Style_Astronomy;

with Acquisition;
with Exposure;
with Name;
with Sensitivity;
with Space;
with Units;

package Feeder is

  type Calibration_State is (Flats_Required, Darks_Required, Ready);

  function Calibration_Status (Telescope_Model : Units.Telescope_Model;
                               Lens_Multiplier : Units.Lens_Multiplier;
                               Camera_Model    : Units.Camera_Model;
                               Parameters      : Acquisition.Camera_Settings) return Calibration_State;

  function Picture_Count return Natural;

  type Picture_Count_Handler is access procedure (Count : Natural);

  procedure Define_Picture_Count_Handler (Handler : not null Picture_Count_Handler);
  -- Reports the number of successfully sent pictures, zero at start and stop.

  procedure Start_Taking_Flats;

  function Taking_Next_Flat_Was_Last return Boolean;

  Server_Not_Connected    : exception;
  Server_Request_Rejected : exception;
  Server_Failed           : exception;
  Darks_Not_Available     : exception;
  Flats_Not_Available     : exception;
  Camera_Not_Covered      : exception;

  procedure Start_Taking_Darks (Target           : Name.Id;
                                Target_Direction : Space.Direction);

  function Taking_Next_Dark_Was_Last return Boolean;

  procedure Start_Taking_Lights (Target           : Name.Id;
                                 Target_Direction : Space.Direction;
                                 Rendering        : Units.Rendering);

  procedure Set_Parameters (Rendering : Units.Rendering);

  procedure Take_Next_Light;

  procedure Stop_Taking;

  function Taking_Exposure return Exposure.Item;

  function Taking_Sensitivity return Sensitivity.Item;

  procedure Define_Lights_Simulation (Id : Name.Id);

  procedure Define_Darks_Simulation;

  procedure Define_Flats_Simulation;

  function Simulated_Filename return String;

  function Is_Simulated return Boolean;

end Feeder;
