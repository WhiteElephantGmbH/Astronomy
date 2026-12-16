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

with Gui.Enumeration_Menu_Of;
with Gui.Radio_Menu_Of;
with Lexicon;
with Text;
with Traces;

package body Targets.Filter is

  package Log is new Traces ("Targets.Filter");

  User_Signal_Update : Update_Signal;

  package Selection_Menu is new Gui.Radio_Menu_Of (Selection_Group);

  procedure Selection_Handler (The_Group  : Selection_Group;
                               The_Filter : String) is
  begin
    Log.Write ("Group  : " & The_Group'image);
    Log.Write ("Filter : " & The_Filter);
    case The_Group is
    when Default =>
      declare
        Selected_Filter : constant Selection := Selection_Of (The_Filter);
      begin
        Log.Write ("Filter: " & Selected_Filter'image);
        Set (The_Selection => Selected_Filter);
        User_Signal_Update.all;
      end;
    when Moon =>
      declare
        Moon_Filter : constant Moon_Feature_Selection := Feature_Of (The_Filter);
      begin
        Log.Write ("Filter: " & Moon_Filter'image);
        Set (The_Feature => Moon_Filter);
        User_Signal_Update.all;
      end;
    when Satellite =>
      null;
    end case;
  exception
  when others =>
    Log.Error ("Selection_Handler");
  end Selection_Handler;


  function Image_Of (Item : Name.Sorting) return String is
  begin
    case Item is
    when Name.No_Sort =>
      return "-";
    when Name.North =>
      return Lexicon.Image_Of (Lexicon.North);
    when Name.North_East =>
      return Lexicon.Image_Of (Lexicon.North) & " " & Lexicon.Image_Of (Lexicon.East);
    when Name.East =>
      return Lexicon.Image_Of (Lexicon.East);
    when Name.South_East =>
      return Lexicon.Image_Of (Lexicon.South) & " " & Lexicon.Image_Of (Lexicon.East);
    when Name.South =>
      return Lexicon.Image_Of (Lexicon.South);
    when Name.South_West =>
      return Lexicon.Image_Of (Lexicon.South) & " " & Lexicon.Image_Of (Lexicon.West);
    when Name.West =>
      return Lexicon.Image_Of (Lexicon.West);
    when Name.North_West =>
      return Lexicon.Image_Of (Lexicon.North) & " " & Lexicon.Image_Of (Lexicon.West);
    when Name.Zenith =>
      return Lexicon.Image_Of (Lexicon.Zenith);
    end case;
  end Image_Of;


  package View_Menu is new Gui.Enumeration_Menu_Of (Name.Sorting, Gui.Radio, Image_Of);

  procedure View_Handler (The_Direction : Name.Sorting) is
  begin
    Log.Write ("Sort Direction: " & The_Direction'img);
    Set (The_Direction);
    Define_Catalog;
  exception
  when others =>
    Log.Error ("Sort_Handler");
  end View_Handler;


  procedure Set (Group : Selection_Group) is
  begin
    Log.Write ("Set Group: " & Group'img);
    Selection_Menu.Set (Group);
    case Group is
    when Default =>
      Set (The_Feature => All_Features);
      Set (The_Selection => All_Objects);
    when Moon =>
      Set (The_Feature => All_Features);
    when Satellite =>
      null;
    end case;
  end Set;


  function Selection_Images return Selection_Menu.Images is

    All_Objects_Image : constant String := Lexicon.Image_Of(Lexicon.All_Objects);

    Default_Selection_Images   : Text.List;
    Moon_Selection_Images      : Text.List;
    Satellite_Selection_Images : constant Text.Vector := [All_Objects_Image];

  begin
    for Element in Selection loop
      Default_Selection_Images.Append (Image_Of (Element));
    end loop;
    for Element in Moon_Feature_Selection loop
      Moon_Selection_Images.Append (Image_Of (Element));
    end loop;
    return [Default   => Default_Selection_Images.Sorted.To_Vector,
            Moon      => Moon_Selection_Images.Sorted.To_Vector,
            Satellite => Satellite_Selection_Images];
  end Selection_Images;


  procedure Create_Menu (Signal_Update : Update_Signal) is
  begin
    User_Signal_Update := Signal_Update;
    Selection_Menu.Create (Lexicon.Image_Of (Lexicon.Selection), Selection_Images, Selection_Handler'access);
    Set (The_Selection => All_Objects);
    View_Menu.Create (Lexicon.Image_Of (Lexicon.Direction), View_Handler'access);
  end Create_Menu;

end Targets.Filter;
