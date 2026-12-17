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

  type Data_Ptr is access Ada.Streams.Stream_Element_Array;

  procedure Free is new Ada.Unchecked_Deallocation (Ada.Streams.Stream_Element_Array, Data_Ptr);

  WS : AWS.Server.HTTP;

  The_Handler : Image_Handler;

  Is_Started : Boolean := False;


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
      P              : constant AWS.Parameters.List := AWS.Status.Parameters (Request);
      Sequence_Image : constant String := P.Get (Url_Names.Sequence);
      Sequence       : constant Natural := (if Sequence_Image = "" then 0 else Natural'value(Sequence_Image));
      Processed      : constant Boolean := P.Get (Url_Names.Processed) = "TRUE";
      Data : Data_Ptr := new Ada.Streams.Stream_Element_Array (1 .. AWS.Status.Binary_Size (Request));
      Last : Ada.Streams.Stream_Element_Offset;
    begin
      AWS.Status.Reset_Body_Index (Request);
      AWS.Status.Read_Body (Request, Data.all, Last);
      if Last /= Data'last then
        raise Program_Error;
      end if;
      The_Handler (Data.all, Sequence, Processed);
      Free (Data);
      Log.Write ("Received JPEG");
    exception
    when others =>
      Free (Data);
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
    The_Handler := Handler;
    AWS.Server.Start (WS,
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
      AWS.Server.Shutdown (WS);
      Is_Started := False;
      Log.Write ("Receiver stopped");
    end if;
  end Close;

end Picture.Receiver;
