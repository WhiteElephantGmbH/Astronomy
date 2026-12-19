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

with Rt;
with Traces;
with User;

package body Renderer is

  package Log is new Traces ("Renderer");

  task type Control is

    entry Define_Handler (Handler : Availability_Handler);

    entry Set_Tones (Item : Units.Tones);

    entry Set_Saturation (Item : Units.Saturation);

    entry Start_Sequence (Target           : Name.Id;
                          Target_Direction : Space.Direction);

    entry Set (Received_Sequence : Sequence_Number);

    entry Is_Actual (Sequence  :     Sequence_Number;
                     Is_Active : out Boolean);

    entry Stop_Sequence;

    entry Finalize;

  end Control;


  The_Control : access Control;


  procedure Start is
  begin
    Log.Write ("start");
    The_Control := new Control;
  end Start;


  procedure Define (Handler : Availability_Handler) is
  begin
    The_Control.Define_Handler (Handler);
  end Define;


  procedure Set (Saturation : Units.Saturation) is
  begin
    The_Control.Set_Saturation (Saturation);
  end Set;


  procedure Set (Tones : Units.Tones) is
  begin
    The_Control.Set_Tones (Tones);
  end Set;


  procedure New_Sequence (Target           : Name.Id;
                          Target_Direction : Space.Direction) is
  begin
    The_Control.Start_Sequence (Target, Target_Direction);
  end New_Sequence;


  procedure Set_Received (Sequence : Sequence_Number) is
  begin
    The_Control.Set (Sequence);
  end Set_Received;


  function Is_Current (Sequence : Sequence_Number) return Boolean is
    Is_Actual : Boolean;
  begin
    The_Control.Is_Actual (Sequence, Is_Actual);
    return Is_Actual;
  end Is_Current;


  procedure Abort_Sequence is
  begin
    The_Control.Stop_Sequence;
    Picture.Stop_Taking;
  end Abort_Sequence;


  procedure Finish is
  begin
    Log.Write ("finish");
    The_Control.Finalize;
  end Finish;


  task body Control is

    Update_Delay : constant Duration := 0.3; -- seconds

    The_Saturation : Units.Saturation := (0.9, 1.0);
    The_Tones      : Units.Tones := (0.00016, 0.00018, 1.0);
    The_Sequence   : Sequence_Number := 0;
    Is_Receiving   : Boolean := False;
    Is_Available   : Boolean := False;

    Has_Update      : Boolean := False;
    The_Update_Time : Rt.Time;

    procedure Null_Handler (Flag : Boolean) is
    begin
      null;
    end Null_Handler;

    Set_Available : Availability_Handler := Null_Handler'unrestricted_access;

    procedure Invalidate is
    begin
      Is_Receiving := False;
      Has_Update := False;
      if Is_Available then
        Is_Available := False;
        Set_Available (False);
      end if;
    end Invalidate;

    procedure Update_Request is
    begin
      The_Update_Time := Rt.In_Future (Update_Delay);
      Has_Update := True;
    end Update_Request;

    procedure Failed (Message : String) is
    begin
      Invalidate;
      Log.Error (Message);
      User.Show_Error (Message);
    end Failed;

    use type Sequence_Number;

  begin -- Control
    loop
      select
        accept Define_Handler (Handler : Availability_Handler) do
          Set_Available := Handler;
        end Define_Handler;
      or
        accept Set_Saturation (Item : Units.Saturation) do
          The_Saturation := Item;
          Update_Request;
        end Set_Saturation;
      or
        accept Set_Tones (Item : Units.Tones) do
          The_Tones := Item;
          Update_Request;
        end Set_Tones;
      or
        accept Start_Sequence (Target           : Name.Id;
                               Target_Direction : Space.Direction) do
          Invalidate;
          The_Sequence := @ + 1;
          Is_Receiving := True;
          Picture.Start_Taking_Lights (Target, Target_Direction, The_Sequence, The_Tones, The_Saturation);
        end Start_Sequence;
      or
        accept Set (Received_Sequence : Sequence_Number) do
          if Is_Receiving and then Received_Sequence = The_Sequence and then not Is_Available then
            Is_Available := True;
            Set_Available (True);
          end if;
        end Set;
      or
        accept Is_Actual (Sequence  :     Sequence_Number;
                          Is_Active : out Boolean)
        do
          Is_Active := The_Sequence = Sequence;
        end Is_Actual;
      or
        accept Stop_Sequence do
          Invalidate;
        end Stop_Sequence;
      or
        accept Finalize;
        exit;
      or
        when Is_Available and Has_Update => delay until The_Update_Time;
        begin
          Picture.Set_Rendering_Parameters (The_Sequence, The_Tones, The_Saturation);
          Has_Update := False;
        exception
        when Picture.Processor_Not_Connected =>
          Failed ("Picture processor not connected.");
        when Picture.Processor_Failed =>
          Failed ("Picture processing failed.");
        end;
      end select;
    end loop;
  exception
  when Occurrance: others =>
    Log.Termination (Occurrance);
  end Control;

end Renderer;
