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

with Targets.Rendering;
with Units;

private package Targets.Data is

  procedure Define (Handler : not null Rendering.Availability_Handler);

  procedure Set (Tones : Units.Tones);

  procedure Set (Saturation : Units.Saturation);

  procedure New_Sequence (Sequence   : out Natural;
                          Tones      : out Units.Tones;
                          Saturation : out Units.Saturation);

  function Is_Current (Sequence : Natural) return Boolean;

  procedure Received (Sequence : Natural);

  procedure Disable;

  procedure Update;

end Targets.Data;
