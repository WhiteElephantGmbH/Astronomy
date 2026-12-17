-- *********************************************************************************************************************
-- *                       (c) 2024 .. 2026 by White Elephant GmbH, Schaffhausen, Switzerland                          *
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

with Picture;
with Targets.Data;

package body Targets.Rendering is

  procedure Define (Handler : not null Availability_Handler) renames Data.Define;

  procedure Set (Tones : Units.Tones) renames Data.Set;

  procedure Set (Saturation : Units.Saturation) renames Data.Set;


  procedure New_Sequence (Target           : Name.Id;
                          Target_Direction : Space.Direction) is
    Sequence   : Natural;
    Tones      : Units.Tones;
    Saturation : Units.Saturation;
  begin
    Data.New_Sequence (Sequence, Tones, Saturation);
    Picture.Start_Taking_Lights (Target, Target_Direction, Sequence, Tones, Saturation);
  end New_Sequence;


  function Is_Current (Sequence : Natural) return Boolean renames Data.Is_Current;

  procedure Received (Sequence : Natural) renames Data.Received;


  procedure Abort_Sequence is
  begin
    Data.Disable;
    Picture.Stop_Taking;
  end Abort_Sequence;

end Targets.Rendering;
