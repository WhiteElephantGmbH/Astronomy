-- *********************************************************************************************************************
-- *                       (c) 2015 .. 2026 by White Elephant GmbH, Schaffhausen, Switzerland                          *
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

with Ada.Calendar;
with Ada.Directories;
with Ada.Iterator_Interfaces;
with Ada.IO_Exceptions;

package File is

  subtype Size is Ada.Directories.File_Size;

  type Folder is new String;

  function Folder_Separator return Character;

  function "+" (Directory : String) return Folder;

  function "+" (Left, Right : String) return Folder;

  function "+" (Left  : Folder;
                Right : String) return Folder;

  function Composure (Directory : Folder;
                      Filename  : String;
                      Extension : String) return String;

  function Composure (Directory : String;
                      Filename  : String;
                      Extension : String) return String;

  function Composure (Directory               : Folder;
                      Filename_With_Extension : String) return String;
  -- no exception

  function Base_Name_Of (Name : String) return String renames Ada.Directories.Base_Name;

  function Extension_Of (Name : String) return String renames Ada.Directories.Extension;

  function Name_Of (Name      : String;
                    Extension : String) return String;
  -- add extension if Name has no extension
  -- no exception

  function Full_Name_Of (Name : String) return String renames Ada.Directories.Full_Name;

  function Full_Name_Of (Name_Or_Directory : String;
                         Current_Directory : String) return String;

  function Is_Legal (Name_Or_Directory : String) return Boolean;

  function Is_Legal_Name (Name : String) return Boolean;
  -- Check a simple filename, without a directory path.

  function Containing_Directory_Of (Name : String) return String renames Ada.Directories.Containing_Directory;

  function Exists (Name : String) return Boolean;
  -- no exception

  function Size_Of (Name : String) return Size renames Ada.Directories.Size;

  function Modification_Time_Of (Name : String) return Ada.Calendar.Time renames Ada.Directories.Modification_Time;

  function Is_Newer (The_Name  : String;
                     Than_Name : String) return Boolean;

  procedure Delete (Name : String);
  -- no exception if no existance

  procedure X_Copy (Source      : String;
                    Destination : String;
                    Pattern     : String := "*"); -- Copy a whole directory including all sub directories and files.

  procedure Rename (Old_Name : String;
                    New_Name : String) renames Ada.Directories.Rename;

  procedure Copy (Source_Name   : String;
                  Target_Name   : String;
                  Form          : String := "") renames Ada.Directories.Copy_File;

  Name_Error : exception renames Ada.Directories.Name_Error;
  Use_Error  : exception renames Ada.Directories.Use_Error;
  In_Use     : exception renames Ada.IO_Exceptions.Use_Error;


  ------------------------
  -- File Iterator Loop --
  ------------------------
  -- Example:
  --          for The_Filename of File.Iterator_For ("C:\Program_Files") loop
  --            Log.Write (The_Filename);
  --          end loop;

  type Item (Name_Length : Natural) is tagged limited private
  with
    Constant_Indexing => Constant_Reference,
    Default_Iterator  => Iterate,
    Iterator_Element  => String;

  function Iterator_For (Name : String) return Item;

  type Cursor is private;

  function Has_More (Data : Cursor) return Boolean;

  package List_Iterator_Interfaces is new Ada.Iterator_Interfaces (Cursor, Has_More);

  function Iterate (The_Item : Item) return List_Iterator_Interfaces.Forward_Iterator'class;

  function Constant_Reference (The_Item     : aliased Item;
                               Unused_Index : Cursor) return String with Inline;

private

  type Cursor_Data is record
    Has_More : Boolean := False;
    Position : Ada.Directories.Search_Type;
  end record;

  type Cursor is access all Cursor_Data;

  type Item (Name_Length : Natural) is tagged limited record
    Name   : String(1..Name_Length);
    Actual : Ada.Directories.Directory_Entry_Type;
    Data   : aliased Cursor_Data;
  end record;

end File;
