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

with Ada.Streams.Stream_IO;
with AWS.Client;
with AWS.Messages;
with AWS.Parameters;
with AWS.Response;
with Sky;
with Stellarium;
with Text;
with Url_Names;

package body Picture.Feeder is

  package SIO renames Ada.Streams.Stream_IO;

  function Base_URL return String is
    Processor_Address : constant String := Network.Image_Of (The_Processor_Address);
    Processor_Port    : constant String := Network.Image_Of (The_Processor_Port);
  begin
    if not Processing_Is_Enabled then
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

  The_Target_Type      : Sky.Object_Type;
  The_Target_Direction : Space.Direction;
  The_Pictures_To_Send : Picture_Count;

  type Exposures     is array (Units.Known_Camera_Model, Sky.Object_Type) of Exposure.Item;
  type Sensitivities is array (Units.Known_Camera_Model, Sky.Object_Type) of Sensitivity.Item;

  use all type Units.Camera_Model;
  use all type Sky.Object_Type;

  Target_Exposure : constant Exposures := [
    Canon_Eos_6D | Canon_Eos_60D => [
      Moon    | Satellite | Unknown        => Exposure.Value ("1/100"),
      Cluster | Double    | Star   | Stars => Exposure.Value ("10"),
      Galaxy  | Nebula    | Quasar         => Exposure.Value ("30")],
    QHY268C | QHY600C => [
      Moon    => Exposure.Value ("0.005"),
      Cluster => Exposure.Value ("5"),
      others  => Exposure.Value ("15")]];

  Target_Sensitivity : constant Sensitivities := [
    Canon_Eos_60D | Canon_Eos_6D => [
      Moon    | Satellite | Unknown        => Sensitivity.Value ("100"),
      Cluster | Double    | Star   | Stars => Sensitivity.Value ("1600"),
      Galaxy  | Nebula    | Quasar         => Sensitivity.Value ("6400")],
    QHY268C | QHY600C => [
      Moon    => Sensitivity.Value ("[]"),
      Cluster => Sensitivity.Value ("[]"),
      others  => Sensitivity.Value ("[]")]];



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
  begin
    Log.Write ("Define parameters for " & Target_Name);
    The_Target_Type := Name.Type_Of (Target);
    Log.Write ("Target Type: " & Text.Legible_Of (The_Target_Type'image));
    The_Exposure := Target_Exposure (Stellarium.Camera_Model, The_Target_Type);
    Log.Write ("Exposure: " & The_Exposure'image);
    The_Sensitivity := Target_Sensitivity (Stellarium.Camera_Model, The_Target_Type);
    Log.Write ("Sensitivity: " & The_Sensitivity'image);
    The_Target_Direction := Target_Direction;
  end Define_Parameters_For;


  function Darks_Filename return String is
  begin
    return Stellarium.Camera_Model'image & '_' & The_Exposure.Filename_Part & "_" & The_Sensitivity.Filename_Part;
  end Darks_Filename;


  function Flats_Filename return String is
  begin
    return Stellarium.Telescope_Model'image & '_' & Stellarium.Camera_Model'image;
  end Flats_Filename;


  procedure Check (Result : AWS.Response.Data) is
    Status : constant AWS.Messages.Status_Code := AWS.Response.Status_Code (Result);
  begin
    if not (Status in AWS.Messages.Success) then
      Log.Error ("Status:" & Status'image);
      if Status in AWS.Messages.S503 and then AWS.Response.Message_Body (Result) = "Picture processing failed." then
        raise Processor_Failed;
      end if;
      raise Processor_Not_Connected;
    end if;
  end Check;


  procedure Send_Next is

    subtype Data_Array  is Ada.Streams.Stream_Element_Array;
    subtype Data_Offset is Ada.Streams.Stream_Element_Offset;

    function Read_File return Data_Array is
      The_File : SIO.File_Type;
      use type Data_Offset;
    begin
      SIO.Open (The_File, SIO.In_File, (case The_Simulation is when None => Filename, when others => Next_Picture));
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
  end Send_Next;


  procedure Store_Darks is
    P : AWS.Parameters.List;
  begin
    Log.Write ("store darks - filename: " & Darks_Filename);
    P.Add (Url_Names.Darks, Darks_Filename);
    Check (AWS.Client.Get (Base_URL & Url_Names.Store_Darks & P.URI_Format));
  end Store_Darks;


  procedure Store_Flats is
    P : AWS.Parameters.List;
  begin
    Log.Write ("store flats - filename: " & Flats_Filename);
    P.Add (Url_Names.Flats, Flats_Filename);
    Check (AWS.Client.Get (Base_URL & Url_Names.Store_Flats & P.URI_Format));
  end Store_Flats;


  The_Sequence   : Sequence_Number;
  The_Tones      : Units.Tones;
  The_Saturation : Units.Saturation;


  procedure Add_Rendering_Parameters (P          : in out AWS.Parameters.List;
                                      Sequence   : Sequence_Number;
                                      Tones      : Units.Tones;
                                      Saturation : Units.Saturation) is
  begin
    P.Add (Url_Names.Sequence, Text.Trimmed(Sequence'image));
    P.Add (Url_Names.Shadows, Text.Trimmed(Tones.Shadows'image));
    P.Add (Url_Names.Midtones, Text.Trimmed(Tones.Midtones'image));
    P.Add (Url_Names.Highlights, Text.Trimmed(Tones.Highlights'image));
    P.Add (Url_Names.Amount, Text.Trimmed(Saturation.Amount'image));
    P.Add (Url_Names.Multiplier, Text.Trimmed(Saturation.Multiplier'image));
  end Add_Rendering_Parameters;


  procedure Send_Rendering_Parameters (Sequence   : Sequence_Number;
                                       Tones      : Units.Tones;
                                       Saturation : Units.Saturation) is
    P : AWS.Parameters.List;
  begin
    Add_Rendering_Parameters (P, Sequence, Tones, Saturation);
    Check (AWS.Client.Get (Base_URL & Url_Names.Rendering_Parameters & P.URI_Format));
  end Send_Rendering_Parameters;


  procedure Send_Light_Parameters is
    P : AWS.Parameters.List;
  begin
    P.Add (Url_Names.Ra, Space.Ra_Image_Of (The_Target_Direction));
    P.Add (Url_Names.Dec, Space.Dec_Image_Of (The_Target_Direction));
    P.Add (Url_Names.Darks, Darks_Filename);
    P.Add (Url_Names.Flats, Flats_Filename);
    P.Add (Url_Names.Camera_Model, Stellarium.Camera_Model'image);
    P.Add (Url_Names.Pixel_Size, Text.Trimmed(Stellarium.Pixel_Size'image));
    P.Add (Url_Names.Focal_Length, Text.Trimmed(Stellarium.Telescope_Focal_Length'image));
    P.Add (Url_Names.Receiver_Port, Network.Image_Of (The_Receiver_Port));
    Add_Rendering_Parameters (P, The_Sequence, The_Tones, The_Saturation);
    declare
      Url : constant String := Base_URL & Url_Names.Light_Parameters & P.URI_Format;
    begin
      Log.Write ("URL: " & Url);
      Check (AWS.Client.Get (Url));
    end;
  end Send_Light_Parameters;


  procedure New_Darks_Sequence (Target           : Name.Id;
                                Target_Direction : Space.Direction) is
    P : AWS.Parameters.List;
  begin
    Log.Write ("new darks sequence for " & Name.Image_Of (Target));
    Check (Start);
    The_Pictures_To_Send := The_Number_Of_Darks;
    Define_Parameters_For (Target, Target_Direction);
    P.Add (Url_Names.Camera_Model, Stellarium.Camera_Model'image);
    declare
      Url : constant String := Base_URL & Url_Names.New_Darks & P.URI_Format;
    begin
      Log.Write ("URL: " & Url);
      Check (AWS.Client.Get (Url));
    end;
    The_Sequence_Type := Darks;
  end New_Darks_Sequence;


  function Send_Next_Dark_Was_Last return Boolean is
    use type Units.Picture_Number;
  begin
    Log.Write ("send next dark");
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
  end Send_Next_Dark_Was_Last;


  procedure New_Flats_Sequence is
    P : AWS.Parameters.List;
  begin
    Log.Write ("new flats sequence");
    Check (Start);
    The_Pictures_To_Send := The_Number_Of_Flats;
    The_Exposure := The_Flats_Exposure;
    The_Sensitivity := The_Flats_Sensitivity;
    P.Add (Url_Names.Camera_Model, Stellarium.Camera_Model'image);
    declare
      Url : constant String := Base_URL & Url_Names.New_Flats & P.URI_Format;
    begin
      Log.Write ("URL: " & Url);
      Check (AWS.Client.Get (Url));
    end;
    The_Sequence_Type := Flats;
  end New_Flats_Sequence;


  function Send_Next_Flat_Was_Last return Boolean is
    use type Units.Picture_Number;
  begin
    Log.Write ("send next flat");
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
  end Send_Next_Flat_Was_Last;


  Is_First_Light : Boolean;

  procedure New_Light_Sequence (Target           : Name.Id;
                                Target_Direction : Space.Direction;
                                Sequence         : Sequence_Number;
                                Tones            : Units.Tones;
                                Saturation       : Units.Saturation) is
  begin
    Log.Write ("new light sequence for " & Name.Image_Of (Target));
    Check (Start);
    Define_Parameters_For (Target, Target_Direction);
    The_Sequence := Sequence;
    The_Tones := Tones;
    The_Saturation := Saturation;
    The_Sequence_Type := Lights;
    Is_First_Light := True;
  end New_Light_Sequence;


  procedure Send_Next_Light is
  begin
    Log.Write ("send next light");
    Check (Lights);
    if Is_First_Light then
      Send_Light_Parameters;
      Is_First_Light := False;
    end if;
    Send_Next;
  end Send_Next_Light;


  procedure Stop is
  begin
    if The_Sequence_Type /= Start then
      begin
        Check (AWS.Client.Get (Base_URL & Url_Names.Stop));
      exception
      when Processor_Not_Connected | Processor_Failed =>
        null;
      end;
      The_Sequence_Type := Start;
    end if;
  end Stop;

end Picture.Feeder;
