-- *********************************************************************************************************************
-- *                            (c) 2026 by White Elephant GmbH, Schaffhausen, Switzerland                             *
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

with Error;
with Section;

package body Acquisition.Parameter is

  Ip_Address_Key      : constant String := Section.Ip_Address_Key;
  Port_Key            : constant String := Section.Port_Key;
  Receiver_Port_Key   : constant String := "Receiver Port";
  Darks_Count_Key     : constant String := "Darks Count";
  Flats_Count_Key     : constant String := "Flats Count";
  Centering_Limit_Key : constant String := "Centering Limit";

  Exposure_Times_Key    : constant String := "Exposure Times";
  Sensitivities_Key     : constant String := "Sensitivities";
  Dark_Limit_Key        : constant String := "Dark Limit";
  Flats_Exposure_Key    : constant String := "Flats Exposure";
  Flats_Sensitivity_Key : constant String := "Flats Sensitivity";

  The_Processor_Address : Network.Ip_Address;
  The_Processor_Port    : Network.Port_Number;
  The_Receiver_Port     : Network.Port_Number;
  The_Number_Of_Darks   : Units.Picture_Count;
  The_Number_Of_Flats   : Units.Picture_Count;
  The_Centering_Limit   : Angle.Degrees := 0.0;

  The_Options : array (Units.Camera_Model) of Camera_Options;

  function Options_For (Model : Units.Camera_Model) return Camera_Options is (The_Options(Model));


  function Is_Configured (Model : Units.Camera_Model) return Boolean is
    Options : Camera_Options renames The_Options(Model);
  begin
    return Options.Exposure_Times /= null and then Options.Exposure_Times'length > 0 and then
           Options.Sensitivities /= null and then Options.Sensitivities'length > 0;
  end Is_Configured;


  function Processor_Address return Network.Ip_Address is (The_Processor_Address);

  function Processor_Port return Network.Port_Number is (The_Processor_Port);

  function Receiver_Port return Network.Port_Number is (The_Receiver_Port);

  function Number_Of_Darks return Units.Picture_Count is (The_Number_Of_Darks);

  function Number_Of_Flats return Units.Picture_Count is (The_Number_Of_Flats);

  function Default_Exposure (Camera : Units.Camera_Model) return Exposure.Item is
    (The_Options(Camera).Exposure_Times(1));

  function Default_Sensitivity (Camera : Units.Camera_Model) return Sensitivity.Item is
    (The_Options(Camera).Sensitivities(1));

  function Centering_Limit return Angle.Degrees is (The_Centering_Limit);


  procedure Define (Handle : Configuration.File_Handle) is

    function Number_Of_Pictures (Key : String) return Units.Picture_Count is
      Minimum : constant Integer := Integer(Units.Picture_Count'first);
      Maximum : constant Integer := Integer(Units.Picture_Count'last);
    begin
      return Units.Picture_Count(Section.Value_Of (Key, Id, Minimum, Maximum));
    end Number_Of_Pictures;

    function Dark_Limit_Of (Camera_Name : String) return Units.Dark_Level is
      Image : constant String := Section.String_Of (Dark_Limit_Key, Camera_Name);
    begin
      return Units.Dark_Level'value(Image);
    exception
    when Constraint_Error =>
      Error.Raise_With ("Incorrect " & Camera_Name & " " & Dark_Limit_Key & ": <" & Image & ">");
    end Dark_Limit_Of;


    procedure Read_Camera_Options is
    begin
      for Model in Units.Known_Camera_Model loop
        declare
          Camera_Name : constant String := Units.Image_Of (Model);
          Options     : Camera_Options renames The_Options(Model);
        begin
          Section.Set (Configuration.Handle_For (Handle, Camera_Name));
          if Section.Exists then
            Options :=
              (Exposure_Times => new Exposure.List'(Section.Exposures_Of (Exposure_Times_Key, Camera_Name)),
               Sensitivities  => new Sensitivity.List'(Section.Sensitivities_Of (Sensitivities_Key, Camera_Name)),
               Dark_Limit     => Dark_Limit_Of (Camera_Name),
               Flats          => (Exposure_Time     => Section.Exposure_Of (Flats_Exposure_Key, Camera_Name),
                                  Sensitivity_Value => Section.Sensitivity_Of (Flats_Sensitivity_Key, Camera_Name)));
            Log.Write (Camera_Name & ' ' & Flats_Exposure_Key & ": " & Options.Flats.Exposure_Time'image);
            Log.Write (Camera_Name & ' ' & Flats_Sensitivity_Key & ": " & Options.Flats.Sensitivity_Value'image);
          else
            Options := (others => <>);
          end if;
        end;
      end loop;
    end Read_Camera_Options;

  begin -- Define
    Section.Set (Configuration.Handle_For (Handle, Id));
    if Section.Exists then
      Log.Write ("Acquisition is enabled");
      The_Processor_Address := Section.Ip_Address_For (Id);
      The_Processor_Port := Section.Port_For (Id);
      The_Receiver_Port := Section.Port_For (Id, Receiver_Port_Key);
      Log.Write (Ip_Address_Key & ": " & Network.Image_Of (The_Processor_Address));
      Log.Write (Port_Key & ": " & Network.Image_Of (The_Processor_Port));
      Log.Write (Receiver_Port_Key & ": " & Network.Image_Of (The_Receiver_Port));
      The_Number_Of_Darks := Number_Of_Pictures (Darks_Count_Key);
      The_Number_Of_Flats := Number_Of_Pictures (Flats_Count_Key);
      Log.Write (Darks_Count_Key & ":" & The_Number_Of_Darks'image);
      Log.Write (Flats_Count_Key & ":" & The_Number_Of_Flats'image);
      if Section.Exists (Centering_Limit_Key) then
        The_Centering_Limit := Section.Degrees_Of (Centering_Limit_Key, Maximum_Centering_Offset);
      end if;
      Log.Write (Centering_Limit_Key & ": " & Angle.Image_Of (Angle."+" (The_Centering_Limit)));
      Read_Camera_Options;
      Is_Enabled := True;
    end if;
  end Define;


  procedure Defaults (Put    : access procedure (Item : String);
                      Camera : Units.Known_Camera_Model) is
  begin
    Put ("[" & Id & "]");
    Put (Ip_Address_Key & "      = Localhost");
    Put (Port_Key & "            = 11000");
    Put (Receiver_Port_Key & "   = 11002");
    Put (Darks_Count_Key & "     = 20");
    Put (Flats_Count_Key & "     = 30");
    Put (Centering_Limit_Key & " = 0""");
    Put ("");
    Put ("[" & Units.Image_Of (Camera) & "]");
    case Camera is
    when Units.Canon_Model =>
      Put (Exposure_Times_Key & "    = 1/1000, 1/100, 1/10, 1, 10, 30, 60.0");
      Put (Sensitivities_Key & "     = 100, 400, 800, 1600, 6400");
      Put (Dark_Limit_Key & "        = 0.05");
      Put (Flats_Exposure_Key & "    = 1/15");
      Put (Flats_Sensitivity_Key & " = 1600");
    when Units.QHY_Model =>
      Put (Exposure_Times_Key & "    = 0.001, 0.01, 0.1, 1.0, 10.0, 30.0, 60.0, 120.0, 240.0");
      Put (Sensitivities_Key & "     = [0; 30], [26; 30], [60; 30]");
      Put (Dark_Limit_Key & "        = 0.05");
      Put (Flats_Exposure_Key & "    = 0.01");
      Put (Flats_Sensitivity_Key & " = [26; 30]");
    end case;
  end Defaults;

end Acquisition.Parameter;
