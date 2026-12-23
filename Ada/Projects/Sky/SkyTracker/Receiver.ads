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

with Ada.Streams;
with Fits;
with Units;

package Receiver is

  type Image_Handler is access procedure (Data      : Ada.Streams.Stream_Element_Array;
                                          Sequence  : Units.Sequence_Number;
                                          Processed : Boolean);

  type Plate_Handler is access procedure (Sequence : Units.Sequence_Number;
                                          Index    : Units.Picture_Number;
                                          Item     : Fits.Plate_Information);

  procedure Define_Plate_Handler (Handler : not null Plate_Handler);

  procedure Start (Handler : not null Image_Handler);

  procedure Close;

end Receiver;
