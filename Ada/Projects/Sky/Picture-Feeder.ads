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

private package Picture.Feeder is

  procedure New_Darks_Sequence (Target           : Name.Id;
                                Target_Direction : Space.Direction);

  function Send_Next_Dark_Was_Last return Boolean;

  procedure New_Flats_Sequence;

  function Send_Next_Flat_Was_Last return Boolean;

  procedure New_Light_Sequence (Target           : Name.Id;
                                Target_Direction : Space.Direction;
                                Sequence         : Sequence_Number;
                                Tones            : Units.Tones;
                                Saturation       : Units.Saturation);

  procedure Send_Rendering_Parameters (Sequence   : Sequence_Number;
                                       Tones      : Units.Tones;
                                       Saturation : Units.Saturation);

  procedure Send_Next_Light;

  procedure Stop;

  Operation_Failed : exception;

end Picture.Feeder;
