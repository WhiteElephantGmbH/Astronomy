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

with AWS.Client;
with AWS.Messages;
with AWS.Parameters;
with AWS.Response;
with GNATCOLL.JSON;
with Os.Process;
with Rt;
with Time;
with Url_Names;

package body Stellarium.Client is

  package AC renames AWS.Client;
  package AM renames AWS.Messages;
  package AP renames AWS.Parameters;
  package AR renames AWS.Response;

  package JS renames GNATCOLL.JSON;

  Http_Timeouts : constant AC.Timeouts_Values := AC.Timeouts (Each => 2.0);

  Is_Startup : Boolean := False;


  function Url (Path : String) return String is
    Host : constant String := Network.Image_Of (The_Remote_Ip_Address);
    Port : constant String := Text.Trimmed (The_Remote_Port_Number'image);
  begin
    return "http://" & Host & ":" & Port & Path;
  end Url;


  function Data_Of (Format : String) return String is
  begin
    return Format(Format'first + 1 .. Format'last); --remove '?'
  end Data_Of;


  function Checked (Result : AR.Data) return AR.Data is
    Status : constant AM.Status_Code := AR.Status_Code (Result);
  begin
    if not (Status in AM.Success) then
      if not Is_Startup then
        Log.Error ("Status:" & AR.Status_Code (Result)'image);
      end if;
      raise Operation_Failed;
    end if;
    return Result;
  end Checked;


  procedure Check (Result : AR.Data) is
    Dummy : constant AR.Data := Checked (Result);
  begin
    null;
  end Check;


  function Get_Response (Path : String) return AR.Data is

  begin
    return Checked (AC.Get (Url (Path), Timeouts => Http_Timeouts));
  end Get_Response;


  function Get_Target return Target_Data is
  begin
    declare
      Response : constant AR.Data := AC.Get (Url ("/api/objects/info?format=json"), Timeouts => Http_Timeouts);
      Result   : constant String := AR.Message_Body (Response);
      Status   : constant AM.Status_Code := AR.Status_Code (Response);
    begin
      if not (Status in AM.Success) then
        if Text.Location_Of ("no current selection", Result) = Text.Not_Found then
          Log.Warning (Status'image & ": " & Result);
        end if;
        return No_Target;
      end if;
      declare
        Value : constant JS.JSON_Value := JS.Read (Result);

        function Image_Of (Item : String) return String is
          String_Value : constant JS.JSON_Value := Value.Get (Item);
        begin
          if String_Value.Is_Empty then
            return "";
          end if;
          return String_Value.Get;
        end Image_Of;

      begin
        declare
          Name         : constant String := Image_Of ("name");
          Designations : constant Text.Strings := Text.Strings_Of (Image_Of ("designations"), Separator => " - ");
          Kind         : constant String := Image_Of ("type");
          Object_Kind  : constant String := Image_Of ("object-type");
          Ra           : constant JS.JSON_Value := Value.Get ("ra");
          Dec          : constant JS.JSON_Value := Value.Get ("dec");
          Ra_J2000     : constant JS.JSON_Value := Value.Get ("raJ2000");
          Dec_J2000    : constant JS.JSON_Value := Value.Get ("decJ2000");
          use type Text.Strings;
        begin
          return (Names           => (if Designations.Count = 0 then +Name else Designations),
                  Kind            => [Kind],
                  Object_Kind     => [Object_Kind],
                  Direction       => Space.Direction_Of (Ra  => Angle.Degrees(Ra.Get_Long_Float),
                                                         Dec => Angle.Degrees(Dec.Get_Long_Float)),
                  Direction_J2000 => Space.Direction_Of (Ra  => Angle.Degrees(Ra_J2000.Get_Long_Float),
                                                         Dec => Angle.Degrees(Dec_J2000.Get_Long_Float)));
        end;
      end;
    end;
  exception
  when Item: others =>
    Log.Termination (Item);
    return No_Target;
  end Get_Target;


  procedure Set_Focus_To (Target_Name : String;
                          Mode        : Focus_Mode) is
    Parameters : AP.List;
    Mode_Image : constant String := Text.Lowercase_Of (Mode'image);
  begin
    Log.Write ("Focus set to " & Target_Name & " - Mode: " & Mode_Image);
    Parameters.Add (Url_Names.Target, Target_Name);
    Parameters.Add (Url_Names.Mode, Mode_Image);
    Check (AC.Post (URL      => Url (Path => "/api/main/focus"),
                    Data     => Data_Of (Parameters.URI_Format),
                    Timeouts => Http_Timeouts));
  end Set_Focus_To;


  Api_Property : constant String := "/api/stelproperty/";

  CCD_Rotation_Angle             : constant String := "Oculars.selectedCCDRotationAngle";
  Oculars_CCD_Index              : constant String := "Oculars.selectedCCDIndex";
  Oculars_Lens_Index             : constant String := "Oculars.selectedLensIndex";
  Oculars_Ocular_Index           : constant String := "Oculars.selectedOcularIndex";
  Oculars_Telescope_Index        : constant String := "Oculars.selectedTelescopeIndex";
  Terminator_Min_Altitude        : constant String := "NomenclatureMgr.terminatorMinAltitude";
  Terminator_Max_Altitude        : constant String := "NomenclatureMgr.terminatorMaxAltitude";
  Flag_Show_Nomenclature         : constant String := "NomenclatureMgr.flagShowNomenclature";
  Flag_Hide_Local_Nomenclature   : constant String := "NomenclatureMgr.flagHideLocalNomenclature";
  Flag_Show_Terminator_Zone_Only : constant String := "NomenclatureMgr.flagShowTerminatorZoneOnly";
  Stel_App_Night_Mode            : constant String := "StelApp.nightMode";
  Stel_Gui_Flag_Show_Quit_Button : constant String := "StelGui.flagShowQuitButton";

  function Get_Properties return JS.JSON_Value is
  begin
    return JS.Read (String'(AR.Message_Body (Get_Response (Api_Property & "list?format=json"))));
  exception
  when others =>
    raise Operation_Failed;
  end Get_Properties;


  function Index_Of (Item : JS.JSON_Value;
                     Id   : String) return Property_Index is
    Json_Value : constant JS.JSON_Value := Item.Get (Id);
  begin
    return Property_Index(Integer'(Json_Value.Get (Url_Names.Value)));
  end Index_Of;


  function Get return Data is

    Properties : constant JS.JSON_Value := Get_Properties;

    function Property_Index_Of (Id : String) return Property_Index is (Index_Of (Properties, Id));

    function Long_Float_Of (Item : String) return Long_Float is
      Json_Value : constant JS.JSON_Value := Properties.Get (Item).Get (Url_Names.Value);
    begin
      case Json_Value.Kind is
      when JS.JSON_Int_Type =>
        return Long_Float (Integer'(Json_Value.Get));
      when JS.JSON_Float_Type =>
        return Json_Value.Get_Long_Float;
      when others =>
        raise Program_Error;
      end case;
    end Long_Float_Of;

  begin -- Get
    declare
      CCD_Index       : constant Property_Index := Property_Index_Of (Oculars_CCD_Index);
      Lens_Index      : constant Property_Index := Property_Index_Of (Oculars_Lens_Index);
      Ocular_Index    : constant Property_Index := Property_Index_Of (Oculars_Ocular_Index);
      Telescope_Index : constant Property_Index := Property_Index_Of (Oculars_Telescope_Index);
    begin
      return (Rotation  => Units.Rotation(Long_Float_Of (CCD_Rotation_Angle)),
              Camera    => Camera (CCD_Index),
              Lens      => (if Lens_Index = Not_Available then No_Lens_Data else Lens (Lens_Index)),
              Ocular    => Ocular (Ocular_Index),
              Telescope => Telescope (Telescope_Index));
    end;
  exception
  when Operation_Failed =>
    raise;
  when Occurrence: others =>
    Log.Termination (Occurrence);
    raise Operation_Failed;
  end Get;


  function Get_Index (Id : String) return Property_Index is
    Properties : constant JS.JSON_Value := Get_Properties;
  begin
    return Index_Of (Properties, Id);
  exception
  when Operation_Failed =>
    raise;
  when Occurrence: others =>
    Log.Termination (Occurrence);
    raise Operation_Failed;
  end Get_Index;


  procedure Set_Property (Id    : String;
                          Value : String) is
    Parameters : AP.List;
  begin
    Parameters.Add (Url_Names.Id, Id);
    Parameters.Add (Url_Names.Value, Value);
    Check (AC.Post (URL      => Url (Path => Api_Property & "set"),
                    Data     => Data_Of (Parameters.URI_Format),
                    Timeouts => Http_Timeouts));
  end Set_Property;


  procedure Set_Property (Id : String) is
  begin
    Set_Property (Id, "true");
  end Set_Property;


  procedure Set_Rotation (Value : Units.Rotation) is
    Value_Image : constant String := Text.Trimmed (Value'image);
  begin
    Log.Write ("Set Rotation: " & Value_Image);
    Set_Property (CCD_Rotation_Angle, Value_Image);
  end Set_Rotation;


  procedure Set_Index (Id    : String;
                       Index : Property_Index) is
    Index_Image : constant String := Text.Trimmed (Index'image);
  begin
    Set_Property (Id, Index_Image);
    if Get_Index (Id) /= Index then
      raise Not_Found;
    end if;
  end Set_Index;


  procedure Set_CCD (Index : Property_Id) is
  begin
    Set_Index (Oculars_CCD_Index, Index);
  end Set_CCD;


  procedure Set_Lens (Index : Property_Index) is
  begin
    Set_Index (Oculars_Lens_Index, Index);
  end Set_Lens;


  procedure Set_Ocular (Index : Property_Id) is
  begin
    Set_Index (Oculars_Ocular_Index, Index);
  end Set_Ocular;


  procedure Set_Telescope (Index : Property_Id) is
  begin
    Set_Index (Oculars_Telescope_Index, Index);
  end Set_Telescope;


  function Night_Mode return Boolean is
    Properties : constant JS.JSON_Value := Get_Properties;
  begin
    return JS.JSON_Value'(Properties.Get (Stel_App_Night_Mode)).Get (Url_Names.Value);
  end Night_Mode;


  procedure Set_Night_Mode (Flag : Boolean) is
    Flag_Image : constant String := Text.Lowercase_Of (Flag'image);
  begin
    Log.Write ("Set Night Mode: " & Flag_Image);
    Set_Property (Stel_App_Night_Mode, Flag_Image);
  end Set_Night_Mode;


  procedure Define_At_Startup (Moon_Terminator : Units.Solar_Elevation_Range;
                               Is_Night_Vision : Boolean;
                               Timeout         : Duration) is
    Minimum_Image : constant String := Text.Trimmed (Moon_Terminator.Minimum'image);
    Maximum_Image : constant String := Text.Trimmed (Moon_Terminator.Maximum'image);
    Retry_Delay   : constant Duration := 1.0;
    Start_Time    : constant Rt.Time := Rt.Now;

    use type Rt.Time;

    function Startup_Time return Duration is (Rt.To_Duration (Rt.Now - Start_Time));

  begin -- Define_At_Startup
    Log.Write ("Remote control URL: " & Url (""));
    Remote_Control_Is_Enabled := False;
    Is_Startup := True;
    while Startup_Time < Timeout loop
      begin
        Set_Property (Flag_Show_Nomenclature);
        Remote_Control_Is_Enabled := True;
        exit;
      exception
      when others =>
        Time.Wait (Duration'Max (0.0, Duration'Min (Retry_Delay, Timeout - Startup_Time)));
      end;
    end loop;
    Is_Startup := False;
    if not Remote_Control_Is_Enabled then
      Log.Warning ("Remote control not enabled");
      return;
    end if;
    Log.Write ("Startup duration:" & Natural(Startup_Time)'image & 's');
    Set_Property (Stel_Gui_Flag_Show_Quit_Button, "false");
    Set_Property (Flag_Hide_Local_Nomenclature);
    Set_Property (Flag_Show_Terminator_Zone_Only);
    Set_Property (Terminator_Min_Altitude, Minimum_Image);
    Set_Property (Terminator_Max_Altitude, Maximum_Image);
    Log.Write ("Moon terminator: " & Minimum_Image & " .. " & Maximum_Image);
    Set_Night_Mode (Is_Night_Vision);
    Os.Process.Disable_Close_Button (The_Process_Id);
  end Define_At_Startup;

end Stellarium.Client;
