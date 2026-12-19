-- *********************************************************************************************************************
-- *                       (c) 2002 .. 2025 by White Elephant GmbH, Schaffhausen, Switzerland                          *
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

with GNAT.Traceback.Symbolic;
with Text;

package body Exceptions is

  function Message_Of (Item : Occurrence) return String is
  begin
    return Text.Trimmed (Ada.Exceptions.Exception_Message (Item));
  end Message_Of;


  function Name_Of (Item : Occurrence) return String is
    Message : constant String := Message_Of (Item);
    Name    : constant String := Ada.Exceptions.Exception_Name (Item);
  begin
    if Message = "" then
      return Name;
    else
      return Name & " (" & Message & ')';
    end if;
  end Name_Of;


  function Information_Of (Item : Occurrence) return String is
  begin
    declare
      Header    : constant String := "Exception: " & Name_Of (Item) & Ascii.Lf;
      Traceback : constant String := GNAT.Traceback.Symbolic.Symbolic_Traceback (Item);
    begin
      if Text.Trimmed (Traceback) = "" then
        return Header & Ada.Exceptions.Exception_Information (Item);
      else
        return Header & Traceback;
      end if;
    end;
  end Information_Of;

end Exceptions;