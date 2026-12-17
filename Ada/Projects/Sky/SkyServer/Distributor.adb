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
with Ada.Unchecked_Deallocation;
with AWS.Client;
with AWS.Messages;
with AWS.Response;
with Text;
with Traces;
with Url_Names;

package body Distributor is

  package Log is new Traces ("Distributor");

  package SIO renames Ada.Streams.Stream_IO;

  subtype Data_Array  is Ada.Streams.Stream_Element_Array;
  subtype Data_Offset is Ada.Streams.Stream_Element_Offset;

  use type Data_Offset;

  type Data_Ptr is access Data_Array;

  procedure Free is new Ada.Unchecked_Deallocation (Data_Array, Data_Ptr);

  The_Receiver_URL : Text.String;


  procedure Define_Receiver (Address : Network.Ip_Address;
                             Port    : Network.Port_Number) is
  begin
    The_Receiver_URL := ["http://" & Network.Image_Of (Address) & ':' & Network.Image_Of (Port) & Url_Names.Image];
    Log.Write ("Receiver: " & The_Receiver_URL.S);
  end Define_Receiver;


  procedure Check (Result : AWS.Response.Data) is
    Status : constant AWS.Messages.Status_Code := AWS.Response.Status_Code (Result);
  begin
    if not (Status in  AWS.Messages.Success) then
      Log.Error ("Status:" & AWS.Response.Status_Code (Result)'image);
    end if;
  end Check;


  procedure Send_Jpeg (Filename : String) is
    The_File : SIO.File_Type;
    Data     : Data_Ptr;
    Last     : Data_Offset;
  begin
    if The_Receiver_URL.S = "" then
      raise Program_Error;
    end if;
    SIO.Open (The_File, SIO.In_File, Filename);
    Data := new Data_Array (1 .. Data_Offset(SIO.Size (The_File)));
    SIO.Read (The_File, Data.all, Last);
    SIO.Close (The_File);
    if Last /= Data'last then
      raise Program_Error with "Incomplete JPEG file read";
    end if;
    Check (AWS.Client.Post (URL          => The_Receiver_URL.S,
                            Data         => Data.all,
                            Content_Type => "image/jpeg"));
    Free (Data);
  exception
  when others =>
    Free (Data);
    if SIO.Is_Open (The_File) then
      SIO.Close (The_File);
    end if;
    raise;
  end Send_Jpeg;


  procedure Send_Fits (Filename : String) is

    function Read_File return Data_Array is
      The_File : SIO.File_Type;
    begin
      SIO.Open (The_File, SIO.In_File, Filename);
      declare
        Size : constant Data_Offset := Data_Offset (SIO.Size (The_File));
        Data : Data_Array(1 .. Size);
        Last : Data_Offset;
      begin
        SIO.Read (The_File, Data, Last);
        SIO.Close (The_File);
        if Last /= Data'last then
          raise Program_Error with "Incomplete FITS file read";
        end if;
        return Data;
      end;
    end Read_File;

  begin -- Send_Fits
    Check (AWS.Client.Post (URL          => "http://Localhost:11001" & Url_Names.Picture,
                            Data         => Read_File,
                            Content_Type => "application/octet-stream"));
  end Send_Fits;

end Distributor;
