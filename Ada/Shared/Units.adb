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

package body Units is

  function Image_Of (Value : Lens_Multiplier) return String is
    Image : constant String := Value'image;
  begin
    return Image(Image'first + 1 .. Image'last);
  end Image_Of;


  function Image_Of (Value : Time_Offset) return String is
    I : constant String := Value'image;
    F : constant Natural := I'first;
  begin
    return (if Value < 0.0 then '-' else '+') & I(F + 1) & I(F + 3 .. F + 5) & '.' & I(F + 6);
  end Image_Of;

end Units;
