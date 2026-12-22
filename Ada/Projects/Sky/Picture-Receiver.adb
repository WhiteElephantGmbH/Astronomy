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

with Ada.Unchecked_Deallocation;
with AWS.Messages;
with AWS.Parameters;
with AWS.Response;
with AWS.Server;
with AWS.Status;
with Url_Names;

package body Picture.Receiver is

  subtype Sequence_Number is Units.Sequence_Number;

  type Data_Ptr is access Ada.Streams.Stream_Element_Array;

  procedure Free is new Ada.Unchecked_Deallocation (Ada.Streams.Stream_Element_Array, Data_Ptr);

  The_Server : AWS.Server.HTTP;
  Show_Image : Image_Handler;
  Is_Started : Boolean := False;


  function Plate_Information_Of (P : AWS.Parameters.List) return Fits.Plate_Information is
    Ra_Image       : constant String := P.Get (Url_Names.Ra);
    Dec_Image      : constant String := P.Get (Url_Names.Dec);
    Rotation_Image : constant String := P.Get (Url_Names.Rotation);
  begin
    if Ra_Image = "" and Dec_Image = "" and Rotation_Image = "" then
      return (others => <>);
    end if;
    return (Available => True,
            Ra        => Angle.Degrees'value(Ra_Image),
            Dec       => Angle.Degrees'value(Dec_Image),
            Rotation  => Units.Rotation'value(Rotation_Image));
  end Plate_Information_Of;


  function Callback (Request : AWS.Status.Data) return AWS.Response.Data is
    use type AWS.Status.Request_Method;
    use type Ada.Streams.Stream_Element_Offset;
  begin
    if AWS.Status.URI (Request) /= Url_Names.Image then
      return AWS.Response.Acknowledge (AWS.Messages.S404, "Not found");
    elsif AWS.Status.Method (Request) /= AWS.Status.POST then
      return AWS.Response.Acknowledge (AWS.Messages.S405, "Method not allowed");
    elsif AWS.Status.Content_Type (Request) /= "image/jpeg" then
      return AWS.Response.Acknowledge (AWS.Messages.S415, "Unsupported media type");
    end if;
    if not AWS.Status.Is_Body_Uploaded (Request) then
      AWS.Server.Get_Message_Body;
    end if;
    if AWS.Status.Binary_Size (Request) = 0 then
      return AWS.Response.Acknowledge (AWS.Messages.S400, "Empty JPEG");
    end if;
    declare
      P           : constant AWS.Parameters.List := AWS.Status.Parameters (Request);
      Sequence    : constant String := P.Get (Url_Names.Sequence);
      Number      : constant Sequence_Number := (if Sequence = "" then 0 else Sequence_Number'value(Sequence));
      Processed   : constant Boolean := P.Get (Url_Names.Processed) = "TRUE";
      Information : Fits.Plate_Information;
      The_Data    : Data_Ptr;
      The_Last    : Ada.Streams.Stream_Element_Offset;
    begin
      begin
        Information := Plate_Information_Of (P);
      exception
      when Constraint_Error =>
        return AWS.Response.Acknowledge (AWS.Messages.S400, "Invalid plate information");
      end;
      The_Data := new Ada.Streams.Stream_Element_Array (1 .. AWS.Status.Binary_Size (Request));
      AWS.Status.Reset_Body_Index (Request);
      AWS.Status.Read_Body (Request, The_Data.all, The_Last);
      if The_Last /= The_Data'last then
        raise Program_Error;
      end if;
      Show_Image (The_Data.all, Number, Processed, Information);
      Free (The_Data);
      Log.Write ("Received JPEG");
    exception
    when others =>
      Free (The_Data);
      raise;
    end;
    return AWS.Response.Build (Content_Type => "text/plain",
                               Message_Body => "OK");
  exception
  when Item: others =>
    Log.Termination (Item);
    raise;
  end Callback;


  procedure Start (Handler : not null Image_Handler) is
  begin
    if Is_Started then
      raise Program_Error;
    end if;
    Show_Image := Handler;
    AWS.Server.Start (The_Server,
                      Name           => "SkyTracker_Receiver",
                      Callback       => Callback'access,
                      Max_Connection => 1,
                      Port           => Natural(The_Receiver_Port));
    Is_Started := True;
    Log.Write ("Receiver started on port " & Network.Image_Of (The_Receiver_Port));
  end Start;


  procedure Close is
  begin
    if Is_Started then
      AWS.Server.Shutdown (The_Server);
      Is_Started := False;
      Log.Write ("Receiver stopped");
    end if;
  end Close;

end Picture.Receiver;
