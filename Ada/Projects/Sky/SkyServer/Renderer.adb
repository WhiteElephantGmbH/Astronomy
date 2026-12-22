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

with Distributor;
with File;
with Image;
with Rt;
with Siril;
with Siril_Interface;
with Traces;
with User;

package body Renderer is

  Id : constant String := "Renderer";

  package Log is new Traces (Id);

  package SI is new Siril_Interface (Id);
  package Session is new Siril (SI);

  type Action is (Idle, Start_Sequence, Copy_Picture, Render, Shutdown);


  protected Action_Handler is

    procedure Request_Sequence (Rendering : Units.Rendering);

    procedure Request_Picture (Information : Fits.Plate_Information);

    function Plate_Solution return Fits.Plate_Information;

    procedure Store (Rendering : Units.Rendering);

    procedure Request (Item : Action);

    entry Get (Item       : out Action;
               Tones      : out Units.Tones;
               Saturation : out Units.Saturation);

    procedure Set_Complete;

    entry Await_Completion;

    procedure Set_Failed;

    function Has_Failed return Boolean;

  private
    The_Action     : Action := Idle;
    The_Rendering  : Units.Rendering := (Seq => 0,
                                         Ton => (0.00016, 0.00018, 1.0),
                                         Sat => (0.9, 1.0));
    Pending_Information : Fits.Plate_Information;

    Is_Changed     : Boolean := False;
    Is_Pending     : Boolean := False;
    Is_Complete    : Boolean := False;
    Is_Failed      : Boolean := False;
  end Action_Handler;


  protected body Action_Handler is

    procedure Request_Sequence (Rendering : Units.Rendering) is
    begin
      Request (Start_Sequence);
      The_Rendering := Rendering;
      Is_Changed := False;
    end Request_Sequence;


    procedure Request_Picture (Information : Fits.Plate_Information) is
    begin
      Request (Copy_Picture);
      Pending_Information := Information;
    end Request_Picture;


    function Plate_Solution return Fits.Plate_Information is (Pending_Information);


    procedure Store (Rendering : Units.Rendering) is
      use type Units.Tones;
      use type Units.Saturation;
      use type Units.Sequence_Number;
    begin
      if not Is_Failed and then Rendering.Seq = The_Rendering.Seq
        and then (Rendering.Ton /= The_Rendering.Ton or Rendering.Sat /= The_Rendering.Sat)
      then
        The_Rendering.Ton := Rendering.Ton;
        The_Rendering.Sat := Rendering.Sat;
        Is_Changed := True;
      end if;
    end Store;


    procedure Request (Item : Action) is
    begin
      if Is_Failed then
        if Item /= Shutdown then
          raise Tasking_Error;
        end if;
        return;
      end if;
      if Is_Pending then
        raise Program_Error;
      end if;
      The_Action := Item;
      Is_Pending := True;
      Is_Complete := False;
    end Request;


    entry Get (Item       : out Action;
               Tones      : out Units.Tones;
               Saturation : out Units.Saturation) when The_Action /= Idle or Is_Changed is
    begin
      Item := (if The_Action = Idle then Render else The_Action);
      Tones := The_Rendering.Ton;
      Saturation := The_Rendering.Sat;
      The_Action := Idle;
      Is_Changed := False;
    end Get;


    procedure Set_Complete is
    begin
      Is_Complete := True;
    end Set_Complete;


    entry Await_Completion when Is_Complete or Is_Failed is
    begin
      Is_Pending := False;
      Is_Complete := False;
    end Await_Completion;


    procedure Set_Failed is
    begin
      Is_Failed := True;
    end Set_Failed;


    function Has_Failed return Boolean is (Is_Failed);

  end Action_Handler;


  task type Manager;

  The_Manager : access Manager;


  procedure Start is
  begin
    if The_Manager /= null then
      raise Program_Error;
    end if;
    The_Manager := new Manager;
  end Start;


  procedure Set (Rendering : Units.Rendering) is
  begin
    Action_Handler.Store (Rendering);
  end Set;


  procedure Await_Action is
  begin
    Action_Handler.Await_Completion;
    if Failed then
      raise Tasking_Error;
    end if;
  end Await_Action;


  procedure New_Sequence (Rendering : Units.Rendering) is
  begin
    Action_Handler.Request_Sequence (Rendering);
    Await_Action;
  end New_Sequence;


  function Failed return Boolean is
  begin
    return Action_Handler.Has_Failed;
  end Failed;


  procedure New_Picture (Information : Fits.Plate_Information) is
  begin
    Action_Handler.Request_Picture (Information);
    Await_Action;
  end New_Picture;


  procedure Close is
  begin
    if The_Manager /= null and then not Failed then
      Action_Handler.Request (Shutdown);
      Action_Handler.Await_Completion;
    end if;
  end Close;


  task body Manager is

    procedure Delete (Filename : String) is
      Max_Retries : constant := 10;
    begin
      for Attempt in 1 .. Max_Retries loop
        begin
          File.Delete (Filename);
          return;
        exception
        when File.In_Use =>
          Log.Warning ("JPEG delete retry" & Attempt'image & " of" & Max_Retries'image);
          if Attempt = Max_Retries then
            raise;
          end if;
          Rt.Wait (0.1);
        end;
      end loop;
    end Delete;

    The_Tones      : Units.Tones;
    The_Saturation : Units.Saturation;
    The_Action     : Action;

    Picture_Available : Boolean := False;
    The_Information   : Fits.Plate_Information;

    procedure Generate_Jpeg is
    begin
      if Picture_Available then
        Delete (Image.Renderer_Jpeg_Filename);
        Session.Open;
        Session.Change_Directory (Image.Renderer_Work_Directory);
        Session.Load (Image.Renderer_Fits_Filename);
        Session.Transfer (The_Tones);
        Session.Set (The_Saturation);
        Session.Save_Jpeg (Image.Picture_Name);
        Session.Close;
        Log.Write ("Generated new picture");
      else
        Log.Warning ("Picture not available");
      end if;
    end Generate_Jpeg;

    procedure Send_Jpeg is
    begin
      if Picture_Available then
        Distributor.Send_Jpeg (Image.Renderer_Jpeg_Filename,
                               Processed   => True,
                               Information => The_Information);
      end if;
    end Send_Jpeg;

  begin -- Manager
    Log.Write ("manager start");
    loop
      Action_Handler.Get (The_Action, The_Tones, The_Saturation);
      case The_Action is
      when Start_Sequence =>
        Picture_Available := False;
        The_Information := (others => <>);
        Action_Handler.Set_Complete;
      when Copy_Picture =>
        Picture_Available := Image.Copied_Fits;
        if Picture_Available then
          The_Information := Action_Handler.Plate_Solution;
        else
          The_Information := (others => <>);
        end if;
        Action_Handler.Set_Complete;
        Generate_Jpeg;
        Send_Jpeg;
      when Render =>
        if Picture_Available then
          Generate_Jpeg;
          Send_Jpeg;
        end if;
      when Shutdown =>
        Action_Handler.Set_Complete;
        exit;
      when Idle =>
        raise Program_Error;
      end case;
    end loop;
    Log.Write ("manager end");
  exception
  when Occurrence: others =>
    Action_Handler.Set_Failed;
    Log.Termination (Occurrence);
    if SI.Has_Open_Session then
      Session.Close_Immediate;
    end if;
    User.Show_Error ("Error: Picture rendering failed!");
  end Manager;

end Renderer;
