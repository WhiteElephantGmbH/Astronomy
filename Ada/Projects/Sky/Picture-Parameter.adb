-- *********************************************************************************************************************
-- *                           (c) 2024 .. 2026 by White Elephant GmbH, Schaffhausen, Switzerland                      *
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

with Directory;
with Error;
with File;
with Section;

package body Picture.Parameter is

  Astap_Key      : constant String := "ASTAP";
  Filename_Key   : constant String := "Filename";

  Processor_Id          : constant String := "Processor";
  Ip_Address_Key        : constant String := Section.Ip_Address_Key;
  Port_Key              : constant String := Section.Port_Key;
  Receiver_Port_Key     : constant String := "Receiver Port";
  Darks_Count_Key       : constant String := "Darks Count";
  Flats_Count_Key       : constant String := "Flats Count";
  Flats_Exposure_Key    : constant String := "Flats Exposure";
  Flats_Sensitivity_Key : constant String := "Flats Sensitivity";

  Exposure_Times_Key : constant String := "Exposure Times";
  Sensitivities_Key  : constant String := "Sensitivities";
  Dark_Limit_Key     : constant String := "Dark Limit";

  The_Options : array (Units.Camera_Model) of Camera_Options;


  function Options_For (Model : Units.Camera_Model) return Camera_Options is (The_Options(Model));

  function Number_Of_Darks return Units.Picture_Count is (The_Number_Of_Darks);

  function Number_Of_Flats return Units.Picture_Count is (The_Number_Of_Flats);

  procedure Define (Handle : Configuration.File_Handle) is

    function Number_Of_Pictures (Key : String) return Units.Picture_Count is
      Minimum : constant Integer := Integer(Units.Picture_Count'first);
      Maximum : constant Integer := Integer(Units.Picture_Count'last);
    begin
      return Units.Picture_Count(Section.Value_Of (Key, Processor_Id, Minimum, Maximum));
    end Number_Of_Pictures;

    function Dark_Limit_Of (Camera_Name : String) return Dark_Level is
    begin
      if not Section.Exists (Dark_Limit_Key) then
        Log.Warning (Dark_Limit_Key & " not configured for " & Camera_Name);
        return Dark_Level'last;
      end if;
      declare
        Image : constant String := Section.String_Of (Dark_Limit_Key, Camera_Name);
      begin
        return Dark_Level'value(Image);
      exception
      when Constraint_Error =>
        Error.Raise_With ("Incorrect " & Camera_Name & " " & Dark_Limit_Key & ": <" & Image & ">");
      end;
    end Dark_Limit_Of;


    procedure Read_Camera_Options is
    begin
      for Model in Units.Known_Camera_Model loop
        declare
          Camera_Name : constant String := Units.Image_Of (Model);
        begin
          Section.Set (Configuration.Handle_For (Handle, Camera_Name));
          if Section.Exists then
            The_Options(Model) := (new Exposure.List'(Section.Exposures_Of (Exposure_Times_Key, Camera_Name)),
                                   new Sensitivity.List'(Section.Sensitivities_Of (Sensitivities_Key, Camera_Name)),
                                   Dark_Limit_Of (Camera_Name));
            declare
              Exposures     : Exposure.List renames The_Options(Model).Exposure_Times.all;
              Sensitivities : Sensitivity.List renames The_Options(Model).Sensitivities.all;
            begin
              if Exposures'length > 0 and then Sensitivities'length > 0 then
                Define_Acquisition (Model, (Exposure_Time     => Exposures(Exposures'first),
                                            Sensitivity_Value => Sensitivities(Sensitivities'first)));
              end if;
            end;
          else
            The_Options(Model) := (others => <>);
          end if;
        end;
      end loop;
    end Read_Camera_Options;

  begin -- Define
    Section.Set (Configuration.Handle_For (Handle, Id));
    Astap.Define (Executable => Section.Filename_Of (Astap_Key));
    declare
      Picture_Filename : constant String := Section.String_Of (Filename_Key);
      Folder           : constant String := File.Containing_Directory_Of (Picture_Filename);
    begin
      if not Directory.Exists (Folder) then
        Error.Raise_With ("Unknown picture directory " & Folder);
      end if;
      Define (Default_Name => Picture_Filename);
    end;
    Section.Set (Configuration.Handle_For (Handle, Processor_Id));
    if Section.Exists then
      Log.Write ("Processing is enabled");
      Processing_Is_Enabled := True;
      The_Processor_Address := Section.Ip_Address_For (Processor_Id);
      The_Processor_Port := Section.Port_For (Processor_Id);
      The_Receiver_Port := Section.Port_For (Processor_Id, Receiver_Port_Key);
      The_Number_Of_Darks := Number_Of_Pictures (Darks_Count_Key);
      The_Number_Of_Flats := Number_Of_Pictures (Flats_Count_Key);
      The_Flats_Exposure := Section.Exposure_Of (Flats_Exposure_Key, Processor_Id);
      Log.Write (Flats_Exposure_Key & ": " & The_Flats_Exposure'image);
      The_Flats_Sensitivity := Section.Sensitivity_Of (Flats_Sensitivity_Key, Processor_Id);
      Log.Write (Flats_Sensitivity_Key & ": " & The_Flats_Sensitivity'image);
      Read_Camera_Options;
    end if;
  end Define;


  function Default_Astap_Executable return String is
  begin
    return Os.System.Program_Files_Folder & "astap\astap.exe";
  end Default_Astap_Executable;


  procedure Defaults (Put          : access procedure (Item : String);
                      Default_Name : String := Temp_Filename) is
  begin
    Put ("[" & Id & "]");
    Put (Astap_Key & "    = " & Default_Astap_Executable);
    Put (Filename_Key & " = " & Default_Name);
    Put ("");
    Put ("[" & Processor_Id & "]");
    Put (Ip_Address_Key & "        = Localhost");
    Put (Port_Key & "              = 11000");
    Put (Receiver_Port_Key & "     = 11002");
    Put (Darks_Count_Key & "       = 20");
    Put (Flats_Count_Key & "       = 30");
    Put (Flats_Exposure_Key & "    = 1/15");
    Put (Flats_Sensitivity_Key & " = 1600");
    Put ("");
    Put ("[" & Units.Image_Of (Units.Canon_Eos_6D) & "]");
    Put (Exposure_Times_Key & " = 10, 30, 60.0");
    Put (Sensitivities_Key & "  = 800, 1600, 6400");
    Put (Dark_Limit_Key & "     = 0.05");
  end Defaults;

end Picture.Parameter;
