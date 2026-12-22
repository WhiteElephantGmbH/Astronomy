-- *********************************************************************************************************************
-- *                               (c) 2024 by White Elephant GmbH, Schaffhausen, Switzerland                          *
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
with Time;
with Units;

package Fits is

  Undefined_Value : exception;

  type Plate_Information is record
    Available : Boolean := False;
    Ra         : Angle.Degrees := 0.0;
    Dec        : Angle.Degrees := 0.0;
    Rotation   : Units.Rotation := 0.0; -- ASTAP convention, without Stellarium's adjustment
  end record;

  function Read_Header (Filename : String) return Boolean;

  function Plate_Solution return Plate_Information;
  -- Read_Header must have been called
  
  function Is_Landscape return Boolean;
  -- Read_Header must have been called

  function Mid_Exposer_Date return Time.JD;
  -- Read_Header must have been called

end Fits;
