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

with Camera;
with Acquisition.Parameter;
with Ada.Containers.Ordered_Maps;
with Persistent;
with Stellarium;
with Text;
with Traces;

package body Storage is

  package Log is new Traces ("Storage");

  type Key is record
    Camera    : Units.Camera_Model;
    Lens      : Units.Lens_Multiplier;
    Target    : Text.String;
    Telescope : Units.Telescope_Model;
  end record;

  type Information is record
    Picture_Saturation : Units.Saturation;
    Picture_Tones      : Units.Tones;
    Camera_Exposure    : Exposure.Item;
    Camera_Sensitivity : Sensitivity.Item;
  end record;


  function Defaults_For (Camera : Units.Camera_Model) return Information is
  begin
    return (Picture_Saturation => Units.Default_Saturation,
            Picture_Tones      => Units.Default_Tones,
            Camera_Exposure    => Acquisition.Parameter.Default_Exposure (Camera),
            Camera_Sensitivity => Acquisition.Parameter.Default_Sensitivity (Camera));
  end Defaults_For;


  function "<" (Left, Right : Key) return Boolean is
    use type Text.String;
    use type Units.Camera_Model;
    use type Units.Lens_Multiplier;
    use type Units.Telescope_Model;
  begin
    if Left.Target /= Right.Target then
      return Left.Target < Right.Target;
    elsif Left.Camera /= Right.Camera then
      return Left.Camera < Right.Camera;
    elsif Left.Telescope /= Right.Telescope then
      return Left.Telescope < Right.Telescope;
    else
      return Left.Lens < Right.Lens;
    end if;
  end "<";


  package Data is new Ada.Containers.Ordered_Maps (Key, Information);

  package Persistent_Storage is new Persistent (Data.Map, Name => "Target_Settings");

  Persistent_Items : Persistent_Storage.Data;

  The_Map : Data.Map renames Persistent_Items.Storage;

  The_Cursor : Data.Cursor;


  procedure Define (Target : Name.Id) is
    Actual_Key : constant Key := (Target    => Text.String_Of (Name.Image_For_Stellarium_Of (Target)),
                                  Camera    => Camera.Actual_Model,
                                  Lens      => Stellarium.Lens_Multiplier,
                                  Telescope => Stellarium.Telescope_Model);
    Is_Inserted : Boolean;
  begin
    Log.Write ("Define Target: " & Name.Image_Of (Target) &
               " - Camera: " & Camera.Model_Image &
               " - Telescope: " & Stellarium.Telescope_Name &
               " - Lens_Multiplier:" & Stellarium.Lens_Multiplier'image);
    The_Map.Insert (Actual_Key, Defaults_For (Actual_Key.Camera), The_Cursor, Is_Inserted);
    if Is_Inserted then
      Log.Write ("New Target: " & Name.Image_Of (Target));
    else
      Log.Write ("Found Target: " & Name.Image_Of (Target));
    end if;
  end Define;


  function Camera_Exposure return Exposure.Item is (Data.Element(The_Cursor).Camera_Exposure);

  function Camera_Sensitivity return Sensitivity.Item is (Data.Element(The_Cursor).Camera_Sensitivity);

  function Picture_Saturation return Units.Saturation is (Data.Element(The_Cursor).Picture_Saturation);

  function Picture_Tones return Units.Tones is (Data.Element(The_Cursor).Picture_Tones);

  procedure Set (Item : Exposure.Item) is
  begin
    Log.Write ("Set Exposure: " & Item'image);
    The_Map(The_Cursor).Camera_Exposure := Item;
  end Set;


  procedure Set (Item : Sensitivity.Item) is
  begin
    Log.Write ("Set Sensitivity: " & Item'image);
    The_Map(The_Cursor).Camera_Sensitivity := Item;
  end Set;


  procedure Set (Saturation : Units.Saturation)is
  begin
    Log.Write ("Set Saturation: " & Units.Image_Of (Saturation));
    The_Map(The_Cursor).Picture_Saturation := Saturation;
  end Set;


  procedure Set (Tones : Units.Tones)is
  begin
    Log.Write ("Set Tones: " & Units.Image_Of (Tones));
    The_Map(The_Cursor).Picture_Tones := Tones;
  end Set;

end Storage;
