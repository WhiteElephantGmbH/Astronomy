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

with Ada.Streams.Stream_IO;
with AWS.Messages;
with AWS.Parameters;
with AWS.Response;
with AWS.Server;
with AWS.Status;
with Exposure;
with File;
with Image;
with Network;
with Processor;
with Renderer;
with Sensitivity;
with Space;
with Text;
with Traces;
with Url_Names;
with Units;

package body Collector is

  package Log is new Traces ("Collector");

  package SIO renames Ada.Streams.Stream_IO;

  task Controller is
    entry Start;
    entry Stopped;
  end Controller;


  procedure Start is
  begin
    Controller.Start;
  end Start;


  WS : AWS.Server.HTTP;

  procedure Close is
  begin
    AWS.Server.Shutdown (WS);
    Controller.Stopped;
  end Close;


  subtype Data_Array  is Ada.Streams.Stream_Element_Array;
  subtype Data_Offset is Ada.Streams.Stream_Element_Offset;

  use type Data_Offset;

  Buffer_Size : constant Data_Offset := 2**16;

  The_Index : Image.Count := 0;

  type Processing is (Stopped, Darks, Flats, Lights);

  The_Processing      : Processing := Stopped;
  The_Dark_Parameters : Processor.Acquisition_Parameters;
  The_Dark_Limit      : Units.Dark_Level := Units.Dark_Level'last;

  procedure Check (Item : Processing) is
  begin
    if The_Processing /= Item then
      raise Program_Error;
    end if;
  end Check;


  function Callback (Request : AWS.Status.Data) return AWS.Response.Data is

    function Acquisition_Of (P : AWS.Parameters.List) return Processor.Acquisition_Parameters is
    begin
      return (Camera_Model      => Units.Known_Camera_Model'value(P.Get (Url_Names.Camera_Model)),
              Exposure_Time     => Exposure.Value (P.Get (Url_Names.Exposure)),
              Sensitivity_Value => Sensitivity.Value (P.Get (Url_Names.Sensitivity)));
    end Acquisition_Of;


    procedure Log_Acquisition (Parameters : Processor.Acquisition_Parameters) is
    begin
      Log.Write ("      - Camera Model: " & Parameters.Camera_Model'image);
      Log.Write ("      - Exposure    : " & Parameters.Exposure_Time'image);
      Log.Write ("      - Sensitivity : " & Parameters.Sensitivity_Value'image);
    end Log_Acquisition;


    function Flats_Id_Of (P : AWS.Parameters.List) return String is
      Id : constant String := P.Get (Url_Names.Flats);
    begin
      if not File.Is_Legal_Name (Id) then
        raise Constraint_Error with "Invalid flats identification";
      end if;
      return Id;
    end Flats_Id_Of;


    function Flats_Filename return String is
      P : constant AWS.Parameters.List := AWS.Status.Parameters (Request);
      Filename : constant String := Flats_Id_Of (P);
    begin
      Log.Write ("Flats - Filename : " & Filename);
      return Filename;
    end Flats_Filename;


    function Calibration_Status (Parameters     : Processor.Acquisition_Parameters;
                                 Flats_Id       : String;
                                 Report_Missing : Boolean) return String is
    begin
      if not Processor.Flats_Available (Flats_Id, Report_Missing) then
        return Url_Names.Response_Flat_Not_Available;
      elsif not Processor.Darks_Available (Parameters, Report_Missing) then
        return Url_Names.Response_Dark_Not_Available;
      else
        return Url_Names.Response_Calibration_Available;
      end if;
    end Calibration_Status;


    function Calibration_Availability return AWS.Response.Data is
    begin
      declare
        P : constant AWS.Parameters.List := AWS.Status.Parameters (Request);
        Status : constant String := Calibration_Status (Acquisition_Of (P), Flats_Id_Of (P),
                                                        Report_Missing => False);
      begin
        return AWS.Response.Build (Content_Type => "text/plain",
                                   Message_Body => Status,
                                   Status_Code  => AWS.Messages.S200);
      end;
    exception
    when Constraint_Error | Exposure.Unknown | Sensitivity.Unknown =>
      return AWS.Response.Acknowledge (AWS.Messages.S400, "Invalid calibration parameters");
    end Calibration_Availability;


    procedure Get_Camera_Parameters is
      P : constant AWS.Parameters.List := AWS.Status.Parameters (Request);
      Camera_Model : constant Units.Camera_Model := Units.Camera_Model'value (P.Get (Url_Names.Camera_Model));
    begin
      Log.Write ("Parameter - Camera_Model: " & Camera_Model'image);
      Image.Set (Camera_Model);
    end Get_Camera_Parameters;


    function Tones_Of (P : AWS.Parameters.List) return Units.Tones is
      Shadows    : constant Units.Tone := Units.Tone'value(P.Get (Url_Names.Shadows));
      Midtones   : constant Units.Tone := Units.Tone'value(P.Get (Url_Names.Midtones));
      Highlights : constant Units.Tone := Units.Tone'value(P.Get (Url_Names.Highlights));
      use type Units.Tone;
    begin
      if Shadows >= Highlights or Midtones = 0.0 or Midtones = 1.0 then
        raise Constraint_Error;
      end if;
      return (Shadows    => Shadows,
              Midtones   => Midtones,
              Highlights => Highlights);
    end Tones_Of;


    function Saturation_Of (P : AWS.Parameters.List) return Units.Saturation is
    begin
      return (Amount     => Units.Saturation_Amount'value(P.Get (Url_Names.Amount)),
              Multiplier => Units.Saturation_Multiplier'value(P.Get (Url_Names.Multiplier)));
    end Saturation_Of;


    function Rendering_Of (P : AWS.Parameters.List) return Units.Rendering is
    begin
      return (Seq => Units.Sequence_Number'value(P.Get (Url_Names.Sequence)),
              Sat => Saturation_Of (P),
              Ton => Tones_Of (P));
    end Rendering_Of;


    The_Light_Parameters : Processor.Light_Parameters;

    procedure Get_Light_Parameters is
      P            : constant AWS.Parameters.List := AWS.Status.Parameters (Request);
      Peer_Address : constant String := AWS.Status.Peername (Request);
    begin
      The_Light_Parameters :=
        (Target => Space.Direction_Of (Ra_Image  => P.Get (Url_Names.Ra),
                                       Dec_Image => P.Get (Url_Names.Dec)),
         Acquisition      => Acquisition_Of (P),
         Flats_Id         => [Flats_Id_Of (P)],
         Pixel_Size       => Units.Pixel_Size'value(P.Get (Url_Names.Pixel_Size)),
         Focal_Length     => Units.Focal_Length'value(P.Get (Url_Names.Focal_Length)),
         Receiver_Address => Network.Ip_Address_Of (Peer_Address),
         Receiver_Port    => Network.Port_Number'value(P.Get (Url_Names.Receiver_Port)),
         Rendering        => Rendering_Of (P));
      Log.Write ("Light - Target  : " & Space.Image_Of (The_Light_Parameters.Target));
      Log.Write ("      - Flats Id: " & The_Light_Parameters.Flats_Id.S);
      Log_Acquisition (The_Light_Parameters.Acquisition);
      Log.Write ("      - Pixel Size  :"  & The_Light_Parameters.Pixel_Size'image);
      Log.Write ("      - Focal Length:"  & The_Light_Parameters.Focal_Length'image);
      Log.Write ("      - Receiver Address: " & Peer_Address);
      Log.Write ("      - Receiver Port   :"  & The_Light_Parameters.Receiver_Port'image);
      Log.Write ("      - Sequence        :"  & The_Light_Parameters.Rendering.Seq'image);
      Log.Write ("      - Tones.Shadows   :"  & The_Light_Parameters.Rendering.Ton.Shadows'image);
      Log.Write ("      - Tones.Midtones  :"  & The_Light_Parameters.Rendering.Ton.Midtones'image);
      Log.Write ("      - Tones.Highlights:"  & The_Light_Parameters.Rendering.Ton.Highlights'image);
      Log.Write ("      - Saturation.Amount    :"  & The_Light_Parameters.Rendering.Sat.Amount'image);
      Log.Write ("      - Saturation.Multiplier:"  & The_Light_Parameters.Rendering.Sat.Multiplier'image);
    end Get_Light_Parameters;

    procedure Get_Picture is
    begin
      AWS.Server.Get_Message_Body;
      declare
        Buffer   : Data_Array (1 .. Buffer_Size);
        Last     : Data_Offset;
        The_File : SIO.File_Type;
        Filename : constant String := Image.Collector_Filename (The_Index);
      begin
        SIO.Create (File => The_File,
                    Mode => SIO.Out_File,
                    Name => Filename);
        while not AWS.Status.End_Of_Body (Request) loop
          AWS.Status.Read_Body (Request, Buffer, Last);
          if Last >= Buffer'first then
            SIO.Write (The_File, Buffer(Buffer'first .. Last));
          end if;
        end loop;
        SIO.Close (The_File);
        Log.Write ("Received " & Filename);
      exception
      when others =>
        if SIO.Is_Open (The_File) then
          SIO.Close (The_File);
        end if;
        raise;
      end;
    end Get_Picture;

    function Dark_Response (Result : Processor.Dark_Result;
                            Final  : Boolean := False) return AWS.Response.Data is
    begin
      case Result.Status is
      when Processor.Dark_Accepted =>
        if Final then
          The_Processing := Stopped;
        end if;
        return AWS.Response.Build (Content_Type => "text/plain",
                                   Message_Body => Text.Trimmed (Result.Level'image),
                                   Status_Code  => AWS.Messages.S200);
      when Processor.Dark_Too_Bright =>
        The_Processing := Stopped;
        if not Final and then not Image.Cleared then
          Log.Warning ("Dark work area not cleared.");
        end if;
        return AWS.Response.Build (Content_Type => "text/plain",
                                   Message_Body => Url_Names.Response_Camera_Not_Covered,
                                   Status_Code  => AWS.Messages.S409);
      when Processor.Dark_Stopped =>
        return AWS.Response.Acknowledge (AWS.Messages.S409, "Dark sequence stopped.");
      end case;
    end Dark_Response;


    function Processing_Failed return AWS.Response.Data is
    begin
      return AWS.Response.Build (Content_Type => "text/plain",
                                 Message_Body => "Picture processing failed.",
                                 Status_Code  => AWS.Messages.S503);
    end Processing_Failed;

    URI : constant String := AWS.Status.URI (Request);

    use type Image.Count;

  begin -- Callback
    Log.Write ("Request " & URI);
    if Processor.Failed or else (Renderer.Failed and URI /= Url_Names.Stop) then
      return Processing_Failed;
    elsif URI = Url_Names.Calibration_Status then
      return Calibration_Availability;
    elsif URI = Url_Names.Rendering_Parameters then
      begin
        Renderer.Set (Rendering_Of (AWS.Status.Parameters (Request)));
      exception
      when Constraint_Error =>
        return AWS.Response.Acknowledge (AWS.Messages.S400, "Invalid rendering parameters");
      end;
      return AWS.Response.Acknowledge (AWS.Messages.S200, "OK");
    elsif URI = Url_Names.New_Darks then
      Check (Stopped);
      if Image.Cleared then
        declare
          P     : constant AWS.Parameters.List := AWS.Status.Parameters (Request);
          Limit : constant String := P.Get (Url_Names.Dark_Limit);
        begin
          The_Dark_Parameters := Acquisition_Of (P);
          The_Dark_Limit := (if Limit = "" then Units.Dark_Level'last
                            else Units.Dark_Level'value(Limit));
        exception
        when Constraint_Error | Exposure.Unknown | Sensitivity.Unknown =>
          return AWS.Response.Acknowledge (AWS.Messages.S400, "Invalid dark parameters");
        end;
        Log.Write ("New dark sequence");
        Log_Acquisition (The_Dark_Parameters);
        Log.Write ("      - Dark limit:" & The_Dark_Limit'image);
        Image.Set (The_Dark_Parameters.Camera_Model);
        The_Processing := Darks;
        The_Index := 0;
        return AWS.Response.Acknowledge (AWS.Messages.S200, "OK");
      else
        Log.Warning ("Dark work area not cleared.");
        return AWS.Response.Acknowledge (AWS.Messages.S300, "WARNING");
      end if;
    elsif URI = Url_Names.New_Flats then
      Check (Stopped);
      if Image.Cleared then
        Get_Camera_Parameters;
        The_Processing := Flats;
        The_Index := 0;
        return AWS.Response.Acknowledge (AWS.Messages.S200, "OK");
      else
        Log.Warning ("Flat work area not cleared.");
        return AWS.Response.Acknowledge (AWS.Messages.S300, "WARNING");
      end if;
    elsif URI = Url_Names.Light_Parameters then
      Check (Stopped);
      Get_Light_Parameters;
      declare
        Status : constant String := Calibration_Status (The_Light_Parameters.Acquisition,
                                                        The_Light_Parameters.Flats_Id.S,
                                                        Report_Missing => True);
      begin
        if Status /= Url_Names.Response_Calibration_Available then
          return AWS.Response.Build (Content_Type => "text/plain",
                                     Message_Body => Status,
                                     Status_Code  => AWS.Messages.S409);
        elsif Image.Cleared then
          Image.Set (The_Light_Parameters.Acquisition.Camera_Model);
          The_Index := 0;
          Processor.New_Sequence (The_Light_Parameters);
          The_Processing := Lights;
          return AWS.Response.Acknowledge (AWS.Messages.S200, "OK");
        else
          Log.Warning ("Light images not cleared.");
          return AWS.Response.Acknowledge (AWS.Messages.S300, "WARNING");
        end if;
      end;
    elsif URI = Url_Names.Picture then
      The_Index := @ + 1;
      Get_Picture;
      case The_Processing is
      when Darks =>
        if The_Index = 1 then
          return Dark_Response (Processor.Check_First_Dark (The_Dark_Limit));
        end if;
      when Flats =>
        null;
      when Lights =>
        Processor.Set (The_Index);
      when Stopped =>
        raise Program_Error;
      end case;
      if Processor.Failed or else Renderer.Failed then
        return Processing_Failed;
      end if;
      return AWS.Response.Build (Content_Type => "text/plain",
                                 Message_Body => "OK");
    elsif URI = Url_Names.Store_Darks then
      Check (Darks);
      if The_Index = 0 then
        return AWS.Response.Acknowledge (AWS.Messages.S400, "No dark frames");
      end if;
      return Dark_Response (Processor.Evaluate_Darks (Parameters => The_Dark_Parameters,
                                                      Count      => The_Index,
                                                      Limit      => The_Dark_Limit),
                            Final => True);
    elsif URI = Url_Names.Store_Flats then
      Processor.Evaluate_Flats (Flats_Filename);
      The_Processing := Stopped;
      return AWS.Response.Acknowledge (AWS.Messages.S200, "OK");
    elsif URI = Url_Names.Stop then
      Processor.Stop;
      The_Processing := Stopped;
      return AWS.Response.Acknowledge (AWS.Messages.S200, "OK");
    else
      raise Constraint_Error;
    end if;
  exception
  when Item: others =>
    The_Processing := Stopped;
    Log.Termination (Item);
    if Processor.Failed or else Renderer.Failed then
      return Processing_Failed;
    end if;
    return AWS.Response.Acknowledge (AWS.Messages.S400, "ERROR");
  end Callback;


  task body Controller is
  begin
    select
      accept Start;
    or
      terminate;
    end select;
    Log.Write ("started");
    Processor.Start;
    AWS.Server.Start (WS,
                      Name     => "Sky_Server",
                      Callback => Callback'access,
                      Host     => Network.Image_Of (Network.Any_Address),
                      Port     => 11000);
    AWS.Server.Wait (AWS.Server.No_Server);
    Processor.Shutdown;
    accept Stopped;
    Log.Write ("finalized");
  exception
  when Item: others =>
    Log.Termination (Item);
    AWS.Server.Shutdown (WS);
    Processor.Shutdown;
  end Controller;

end Collector;
