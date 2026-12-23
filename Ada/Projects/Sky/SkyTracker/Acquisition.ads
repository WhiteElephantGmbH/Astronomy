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

with Exposure;
with Fits;
with Name;
with Sensitivity;
with Space;
with Units;
private with Traces;

package Acquisition is

  type Acquisition_Parameters is record
    Exposure_Time     : Exposure.Item;
    Sensitivity_Value : Sensitivity.Item;
  end record;

  function Enabled return Boolean;

  procedure Set (Model : Units.Camera_Model;
                 Item  : Exposure.Item);

  procedure Set (Model : Units.Camera_Model;
                 Item  : Sensitivity.Item);

  function Acquisition_Available (Model : Units.Camera_Model) return Boolean;

  function Selected_Parameters (Model : Units.Camera_Model) return Acquisition_Parameters;

  Acquisition_Not_Configured : exception;

  type Operation_Mode is (None, Lights, Darks, Flats);
  subtype Taking_Mode is Operation_Mode range Lights .. Flats;

  type Operation_State is (Idle, Preparing, Ready, Capturing, Sending, Centering, Ending);

  type Information is record
    Mode  : Operation_Mode := None;
    State : Operation_State := Idle;
  end record;

  type Mount_State is (Tracking, Busy, Unavailable);

  procedure Start;

  procedure Start_Taking (Item      : Taking_Mode;
                          Target    : Name.Id;
                          Direction : Space.Direction);

  procedure Update_Mount (Item : Mount_State);
  -- Called by the telescope control task on each existing information update.

  Maximum_Centering_Offset : constant := 5.0 / 60.0; -- degrees

  type Centering_Request is record
    Target   : Name.Id := Name.No_Id;
    Desired  : Space.Direction := Space.Unknown_Direction;
    Measured : Space.Direction := Space.Unknown_Direction;
  end record;

  procedure Take_Centering (Item : out Centering_Request);
  procedure Centered;

  procedure Received (Sequence : Units.Sequence_Number;
                      Index    : Units.Picture_Number;
                      Item     : Fits.Plate_Information);

  function Actual return Information;

  function Active return Boolean;

  procedure Request_End;
  -- Signals the end without waiting (e.g. for a mount Stop).

  procedure End_Taking;
  -- Returns after capture and the processing sequence have been stopped.

  procedure Finish;

private

  Id : constant String := "Acquisition";

  package Log is new Traces (Id);

  procedure Define_Acquisition (Model : Units.Camera_Model;
                                Item  : Acquisition_Parameters);

  Is_Enabled : Boolean := False;

end Acquisition;
