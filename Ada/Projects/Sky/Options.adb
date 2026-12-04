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

with Gui;
with Lexicon;
with Stellarium;
with Traces;

package body Options is

  package Log is new Traces ("Options");

  Night_Vision_Menu   : Gui.Checked_Menu_Item;
  Night_Vision_Is_Set : Boolean := Gui.Is_Astronomy_Mode;

  function Is_Night_Vision return Boolean is (Night_Vision_Is_Set);


  procedure Night_Vision_Handler (Unused_Item : Gui.Information) is
    pragma Unreferenced (Unused_Item);
  begin
    Night_Vision_Is_Set := Gui.Is_Set (Night_Vision_Menu);
    Log.Write ("Handler - Night vision: " & Is_Night_Vision'image);
    if Night_Vision_Is_Set then
      Gui.Set_Color_Mode (Gui.Astronomy);
      if Stellarium.Has_Remote_Control then
        Stellarium.Set (Stellarium.Night_Vision);
      end if;
    else
      Gui.Set_Color_Mode (Gui.Normal);
      if Stellarium.Has_Remote_Control then
        Stellarium.Set (Stellarium.Daylight);
      end if;
    end if;
  end Night_Vision_Handler;


  procedure Create_Menu is
    Options_Menu : constant Gui.Menu := Gui.Add_Menu (Lexicon.Image_Of (Lexicon.Option));
    Night_Vision : constant String := Lexicon.Image_Of (Lexicon.Night_Vision);
  begin
    Night_Vision_Menu := Gui.Add_Menu_Item (Night_Vision, Options_Menu, Night_Vision_Handler'access);
    if Night_Vision_Is_Set then
      Gui.Set (Night_Vision_Menu);
    end if;
  end Create_Menu;


  procedure Set_Night_Vision is
  begin
    if not Night_Vision_Is_Set then
      Night_Vision_Is_Set := True;
      Log.Write ("Set Night Vision");
      Gui.Set (Night_Vision_Menu);
      Gui.Set_Color_Mode (Gui.Astronomy);
    end if;
  end Set_Night_Vision;


  procedure Clear_Night_Vision is
  begin
    if Night_Vision_Is_Set then
      Night_Vision_Is_Set := False;
      Log.Write ("Clear Night Vision");
      Gui.Clear (Night_Vision_Menu);
      Gui.Set_Color_Mode (Gui.Normal);
    end if;
  end Clear_Night_Vision;

end Options;
