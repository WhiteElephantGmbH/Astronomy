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

with Acquisition.Parameter;
with Ada.Streams.Stream_IO;
with AWS.Client;
with AWS.Messages;
with AWS.Parameters;
with AWS.Response;
with Camera;
with File;
with Network;
with Picture;
with Stellarium;
with Text;
with Traces;
with Url_Names;

package body Feeder is

  package Log is new Traces ("Feeder");

  package SIO renames Ada.Streams.Stream_IO;

  function Base_URL return String is
    Processor_Address : constant String := Network.Image_Of (Acquisition.Parameter.Processor_Address);
    Processor_Port    : constant String := Network.Image_Of (Acquisition.Parameter.Processor_Port);
  begin
    if not Acquisition.Enabled then
      raise Program_Error;
    end if;
    return "http://" & Processor_Address & ':' & Processor_Port;
  end Base_URL;

  type Sequence_Type is (Start, Darks, Flats, Lights);

  The_Sequence_Type : Sequence_Type := Start;

  procedure Check (Sequence : Sequence_Type) is
  begin
    if Sequence /= The_Sequence_Type then
      raise Program_Error;
    end if;
  end Check;

  The_Camera_Model     : Units.Known_Camera_Model;
  The_Exposure         : Exposure.Item;
  The_Sensitivity      : Sensitivity.Item;
  The_Target_Direction : Space.Direction;
  The_Pictures_To_Send : Units.Picture_Count;
  The_Flats_Id         : Text.String;

  The_Picture_Count : Natural := 0;
  The_Count_Handler : Picture_Count_Handler := null;

  type Simulation is (None, Darks, Flats, M13, M15, M27, M57, M103, NGC_6992, NGC_7331);

  subtype Simulation_Target is Simulation range M13 .. Simulation'last;

  The_Simulation   : Simulation := None;
  Simulation_Index : Positive := 1;


  function Picture_Count return Natural is (The_Picture_Count);


  procedure Define_Picture_Count_Handler (Handler : not null Picture_Count_Handler) is
  begin
    The_Count_Handler := Handler;
    The_Count_Handler (The_Picture_Count);
  end Define_Picture_Count_Handler;


  procedure Report_Picture_Count (Count : Natural) is
  begin
    The_Picture_Count := Count;
    if The_Count_Handler /= null then
      The_Count_Handler (Count);
    end if;
  end Report_Picture_Count;

  Response_No_Master_Dark : constant String := Url_Names.Response_Dark_Not_Available;
  Response_No_Master_Flat : constant String := Url_Names.Response_Flat_Not_Available;


  function Next_Picture return String is
    Picture_Name  : constant String := Simulated_Filename;
  begin
    Log.Write ("Simulated Picture: " & Picture_Name);
    Simulation_Index := @ + 1;
    return Picture_Name;
  end Next_Picture;


  procedure Define_Parameters_For (Target           : Name.Id;
                                   Target_Direction : Space.Direction) is
    Target_Name : constant String := Name.Image_Of (Target);
    Model       : constant Units.Camera_Model := Camera.Actual_Model;
    Parameters  : constant Acquisition.Camera_Settings := Acquisition.Selected_Settings;
  begin
    Log.Write ("Define parameters for " & Target_Name);
    Log.Write ("Target Type: " & Text.Legible_Of (Name.Type_Of (Target)'image));
    The_Camera_Model := Model;
    The_Exposure := Parameters.Exposure_Time;
    Log.Write ("Exposure: " & The_Exposure'image);
    The_Sensitivity := Parameters.Sensitivity_Value;
    Log.Write ("Sensitivity: " & The_Sensitivity'image);
    The_Target_Direction := Target_Direction;
  end Define_Parameters_For;


  procedure Add_Acquisition_Parameters (P          : in out AWS.Parameters.List;
                                        Model      : Units.Camera_Model;
                                        Parameters : Acquisition.Camera_Settings) is
  begin
    P.Add (Url_Names.Camera_Model, Model'image);
    P.Add (Url_Names.Exposure, Parameters.Exposure_Time'image);
    P.Add (Url_Names.Sensitivity, Parameters.Sensitivity_Value'image);
  end Add_Acquisition_Parameters;


  procedure Add_Acquisition_Parameters (P : in out AWS.Parameters.List) is
  begin
    Add_Acquisition_Parameters (P, The_Camera_Model, (The_Exposure, The_Sensitivity));
  end Add_Acquisition_Parameters;


  function Flats_Filename (Telescope_Model : Units.Telescope_Model;
                           Lens_Multiplier : Units.Lens_Multiplier;
                           Model           : Units.Camera_Model) return String is
  begin
    return Telescope_Model'image & "_LENS_" & Units.Image_Of (Lens_Multiplier) & '_' & Model'image;
  end Flats_Filename;


  function Flats_Filename (Model : Units.Camera_Model) return String is
  begin
    return Flats_Filename (Stellarium.Telescope_Model, Stellarium.Lens_Multiplier, Model);
  end Flats_Filename;


  procedure Check (Result : AWS.Response.Data) is
    Status   : constant AWS.Messages.Status_Code := AWS.Response.Status_Code (Result);
    Response : constant String := AWS.Response.Message_Body (Result);
  begin
    if Status in AWS.Messages.S409 and then Response = Response_No_Master_Dark then
      Log.Warning (Response_No_Master_Dark);
      raise Darks_Not_Available;
    elsif Status in AWS.Messages.S409 and then Response = Response_No_Master_Flat then
      Log.Warning (Response_No_Master_Flat);
      raise Flats_Not_Available;
    elsif Status in AWS.Messages.S409 and then Response = Url_Names.Response_Camera_Not_Covered then
      Log.Warning (Url_Names.Response_Camera_Not_Covered);
      raise Camera_Not_Covered;
    elsif not (Status in AWS.Messages.Success) then
      if Status in AWS.Messages.S408 or else
        (Status in AWS.Messages.S400 and then Text.Location_Of (" request error. ", Response) /= Text.Not_Found)
      then
        declare
          Line_End : constant Natural := Text.Location_Of (Ascii.Lf, Response);
          Message  : constant String := (if Line_End = Text.Not_Found then Response
                                         else Text.Trimmed (Response(Response'first .. Line_End - 1)));
        begin
          Log.Error ("Status: " & Status'image & " - " & Message);
        end;
        raise Server_Not_Connected;
      end if;
      Log.Error ("Status: " & Status'image & " - " & Response);
      if Status in AWS.Messages.S503 and then Response = "Picture processing failed." then
        raise Server_Failed;
      else
        raise Server_Request_Rejected;
      end if;
    end if;
  end Check;


  function Calibration_Status (Telescope_Model : Units.Telescope_Model;
                               Lens_Multiplier : Units.Lens_Multiplier;
                               Camera_Model    : Units.Camera_Model;
                               Parameters      : Acquisition.Camera_Settings) return Calibration_State is
    P : AWS.Parameters.List;
  begin
    P.Add (Url_Names.Flats, Flats_Filename (Telescope_Model, Lens_Multiplier, Camera_Model));
    Add_Acquisition_Parameters (P, Camera_Model, Parameters);
    declare
      Result   : constant AWS.Response.Data := AWS.Client.Get (Base_URL & Url_Names.Calibration_Status & P.URI_Format);
      Response : constant String := AWS.Response.Message_Body (Result);
    begin
      Check (Result);
      if Response = Url_Names.Response_Calibration_Available then
        return Ready;
      elsif Response = Response_No_Master_Flat then
        return Flats_Required;
      elsif Response = Response_No_Master_Dark then
        return Darks_Required;
      else
        Log.Error ("Invalid calibration status: " & Response);
        raise Server_Failed;
      end if;
    end;
  end Calibration_Status;


  procedure Send_Next is

    subtype Data_Array  is Ada.Streams.Stream_Element_Array;
    subtype Data_Offset is Ada.Streams.Stream_Element_Offset;

    function Read_File return Data_Array is
      The_File : SIO.File_Type;
      use type Data_Offset;
    begin
      SIO.Open (The_File, SIO.In_File, (case The_Simulation is
                                        when None => Picture.Filename,
                                        when others => Next_Picture));
      declare
        Size : constant Data_Offset := Data_Offset (SIO.Size (The_File));
        Data : Data_Array (1 .. Size);
        Last : Data_Offset;
      begin
        SIO.Read (The_File, Data, Last);
        SIO.Close (The_File);
        if Last /= Data'last then
          raise Program_Error with "Incomplete picture file read";
        end if;
        return Data;
      end;
    end Read_File;

  begin -- Send_Next
    Check (AWS.Client.Post (URL          => Base_URL & Url_Names.Picture,
                            Data         => Read_File,
                            Content_Type => "application/octet-stream"));
    Report_Picture_Count (The_Picture_Count + 1);
  end Send_Next;


  procedure Store_Darks is
  begin
    Log.Write ("store darks");
    Check (AWS.Client.Get (Base_URL & Url_Names.Store_Darks));
  end Store_Darks;


  procedure Store_Flats is
    P : AWS.Parameters.List;
  begin
    Log.Write ("store flats - filename: " & The_Flats_Id.S);
    P.Add (Url_Names.Flats, The_Flats_Id.S);
    Check (AWS.Client.Get (Base_URL & Url_Names.Store_Flats & P.URI_Format));
  end Store_Flats;


  The_Rendering : Units.Rendering;


  procedure Add_Rendering_Parameters (P         : in out AWS.Parameters.List;
                                      Rendering : Units.Rendering) is
    Tones      : Units.Tones renames Rendering.Ton;
    Saturation : Units.Saturation renames Rendering.Sat;
  begin
    P.Add (Url_Names.Sequence, Text.Trimmed(Rendering.Seq'image));
    P.Add (Url_Names.Shadows, Text.Trimmed(Tones.Shadows'image));
    P.Add (Url_Names.Midtones, Text.Trimmed(Tones.Midtones'image));
    P.Add (Url_Names.Highlights, Text.Trimmed(Tones.Highlights'image));
    P.Add (Url_Names.Amount, Text.Trimmed(Saturation.Amount'image));
    P.Add (Url_Names.Multiplier, Text.Trimmed(Saturation.Multiplier'image));
  end Add_Rendering_Parameters;


  procedure Set_Parameters (Rendering : Units.Rendering) is
    P : AWS.Parameters.List;
  begin
    Add_Rendering_Parameters (P, Rendering);
    Check (AWS.Client.Get (Base_URL & Url_Names.Rendering_Parameters & P.URI_Format));
  end Set_Parameters;


  procedure Send_Light_Parameters is
    P : AWS.Parameters.List;
  begin
    P.Add (Url_Names.Ra, Space.Ra_Image_Of (The_Target_Direction));
    P.Add (Url_Names.Dec, Space.Dec_Image_Of (The_Target_Direction));
    P.Add (Url_Names.Flats, Flats_Filename (The_Camera_Model));
    Add_Acquisition_Parameters (P);
    P.Add (Url_Names.Pixel_Size, Text.Trimmed(Stellarium.Pixel_Size'image));
    P.Add (Url_Names.Focal_Length, Text.Trimmed(Stellarium.Telescope_Focal_Length'image));
    P.Add (Url_Names.Receiver_Port, Network.Image_Of (Acquisition.Parameter.Receiver_Port));
    Add_Rendering_Parameters (P, The_Rendering);
    declare
      Url : constant String := Base_URL & Url_Names.Light_Parameters & P.URI_Format;
    begin
      Log.Write ("URL: " & Url);
      Check (AWS.Client.Get (Url));
    end;
  end Send_Light_Parameters;


  procedure Start_Taking_Flats is
    Model   : constant Units.Camera_Model := Camera.Actual_Model;
    Options : constant Acquisition.Parameter.Camera_Options := Acquisition.Parameter.Options_For (Model);
    P       : AWS.Parameters.List;
  begin
    Log.Write ("start taking flats");
    Check (Start);
    The_Pictures_To_Send := Acquisition.Parameter.Number_Of_Flats;
    The_Camera_Model := Model;
    The_Exposure := Options.Flats.Exposure_Time;
    The_Sensitivity := Options.Flats.Sensitivity_Value;
    The_Flats_Id := [Flats_Filename (The_Camera_Model)];
    P.Add (Url_Names.Camera_Model, The_Camera_Model'image);
    declare
      Url : constant String := Base_URL & Url_Names.New_Flats & P.URI_Format;
    begin
      Log.Write ("URL: " & Url);
      Check (AWS.Client.Get (Url));
    end;
    The_Sequence_Type := Flats;
    Report_Picture_Count (0);
  end Start_Taking_Flats;


  function Taking_Next_Flat_Was_Last return Boolean is
    use type Units.Picture_Number;
  begin
    Log.Write ("taking next flat was last");
    Check (Flats);
    Send_Next;
    case The_Sequence_Type is
    when Flats =>
      if The_Pictures_To_Send = 1 then
        Store_Flats;
        The_Sequence_Type := Start;
        return True;
      else
        The_Pictures_To_Send := @ - 1;
        return False;
      end if;
    when others =>
      raise Program_Error;
    end case;
  end Taking_Next_Flat_Was_Last;


  procedure Start_Taking_Darks (Target           : Name.Id;
                                Target_Direction : Space.Direction) is
    P : AWS.Parameters.List;
  begin
    Log.Write ("start taking darks for " & Name.Image_Of (Target));
    Check (Start);
    The_Pictures_To_Send := Acquisition.Parameter.Number_Of_Darks;
    Define_Parameters_For (Target, Target_Direction);
    Add_Acquisition_Parameters (P);
    P.Add (Url_Names.Dark_Limit, Text.Trimmed (Acquisition.Parameter.Options_For (The_Camera_Model).Dark_Limit'image));
    declare
      Url : constant String := Base_URL & Url_Names.New_Darks & P.URI_Format;
    begin
      Log.Write ("URL: " & Url);
      Check (AWS.Client.Get (Url));
    end;
    The_Sequence_Type := Darks;
    Report_Picture_Count (0);
  end Start_Taking_Darks;


  function Taking_Next_Dark_Was_Last return Boolean is
    use type Units.Picture_Number;
  begin
    Log.Write (" taking next dark was last");
    Check (Darks);
    The_Simulation := None;
    Send_Next;
    case The_Sequence_Type is
    when Darks =>
      if The_Pictures_To_Send = 1 then
        Store_Darks;
        The_Sequence_Type := Start;
        return True;
      else
        The_Pictures_To_Send := @ - 1;
        return False;
      end if;
    when others =>
      raise Program_Error;
    end case;
  exception
  when Camera_Not_Covered =>
    The_Sequence_Type := Start;
    raise;
  end Taking_Next_Dark_Was_Last;


  procedure Start_Taking_Lights (Target           : Name.Id;
                                 Target_Direction : Space.Direction;
                                 Rendering        : Units.Rendering) is
  begin
    Log.Write ("start taking lights for " & Name.Image_Of (Target));
    Check (Start);
    Define_Parameters_For (Target, Target_Direction);
    The_Rendering := Rendering;
    The_Sequence_Type := Lights;
    Send_Light_Parameters;
    Report_Picture_Count (0);
  exception
  when Darks_Not_Available | Flats_Not_Available =>
    The_Sequence_Type := Start;
    raise;
  end Start_Taking_Lights;


  procedure Take_Next_Light is
  begin
    Log.Write ("take next light");
    Check (Lights);
    Send_Next;
  end Take_Next_Light;


  procedure Stop_Taking is
  begin
    Log.Write ("stop taking");
    if The_Sequence_Type /= Start then
      begin
        Check (AWS.Client.Get (Base_URL & Url_Names.Stop));
      exception
      when Server_Not_Connected | Server_Request_Rejected | Server_Failed =>
        null;
      when Occurrence: others =>
        Log.Termination (Occurrence);
      end;
      The_Sequence_Type := Start;
    end if;
    Report_Picture_Count (0);
  end Stop_Taking;


  function Taking_Exposure return Exposure.Item is (The_Exposure);

  function Taking_Sensitivity return Sensitivity.Item is (The_Sensitivity);


  function Defined_Simulation (Item : Simulation) return Boolean is
  begin
    if Units.Is_Simulation then
      Simulation_Index := 1;
      The_Simulation := Item;
      if File.Exists (Simulated_Filename) then
        return True;
      end if;
    end if;
    The_Simulation := None;
    return False;
  end Defined_Simulation;


  procedure Define_Lights_Simulation (Id : Name.Id) is
    Parts : constant Text.Strings := Text.Strings_Of (Name.Image_Of (Id), Separator => '[');
    Image : constant String := Text.Identifier_Of (Parts(1));
  begin
    if Defined_Simulation (Simulation_Target'value(Image)) then
      Log.Write ("Defined lights simulation for " & The_Simulation'image);
      return;
    end if;
  exception
  when others =>
    The_Simulation := None;
  end Define_Lights_Simulation;


  procedure Define_Darks_Simulation is
  begin
    if Defined_Simulation (Darks) then
      Log.Write ("Defined Dark simulation");
    end if;
  end Define_Darks_Simulation;


  procedure Define_Flats_Simulation is
  begin
    if Defined_Simulation (Flats) then
      Log.Write ("Defined Flat simulation");
    end if;
  end Define_Flats_Simulation;


  function Simulated_Filename return String is
    Index_Image   : constant String := "000" & Text.Trimmed (Simulation_Index'image);
    Picture_Index : constant String := Index_Image(Index_Image'last - 3 .. Index_Image'last);
  begin
    return "D:\Pictures\" & The_Simulation'image & "\Image_" & Picture_Index & Camera.File_Extension;
  end Simulated_Filename;

  function Is_Simulated return Boolean is (The_Simulation /= None);

end Feeder;
