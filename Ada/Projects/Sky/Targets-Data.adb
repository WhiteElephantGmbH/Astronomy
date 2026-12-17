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

with Picture;
with Traces;
with User;

package body Targets.Data is

  package Log is new Traces ("Targets.Data");

  protected Parameters is

    procedure Set_Handler (Handler : not null Rendering.Availability_Handler);

    procedure Set_Tones (Tones : Units.Tones);

    procedure Set_Saturation (Saturation : Units.Saturation);

    procedure Start_Sequence (Sequence   : out Natural;
                              Tones      : out Units.Tones;
                              Saturation : out Units.Saturation);

    function Is_Actual_Sequence (Sequence : Natural) return Boolean;

    procedure Picture_Received (Sequence : Natural);

    procedure Invalidate;

    procedure Disable_If_Current (Sequence :     Natural;
                                  Disabled : out Boolean);

    procedure Take (Sequence   : out Natural;
                    Tones      : out Units.Tones;
                    Saturation : out Units.Saturation;
                    Changed    : out Boolean);

    procedure Availability (Handler   : out Rendering.Availability_Handler;
                            Available : out Boolean);
  private
    The_Handler    : Rendering.Availability_Handler;
    The_Sequence   : Natural := 0;
    The_Tones      : Units.Tones := (0.00016, 0.00018, 1.0);
    The_Saturation : Units.Saturation := (0.9, 1.0);
    Is_Receiving   : Boolean := False;
    Is_Available   : Boolean := False;
    Is_Changed     : Boolean := False;
    Was_Available  : Boolean := False;
  end Parameters;


  protected body Parameters is

    procedure Set_Handler (Handler : not null Rendering.Availability_Handler) is
    begin
      The_Handler := Handler;
    end Set_Handler;


    procedure Set_Tones (Tones : Units.Tones) is
      use type Units.Tones;
    begin
      if Tones /= The_Tones then
        The_Tones := Tones;
        Is_Changed := True;
      end if;
    end Set_Tones;


    procedure Set_Saturation (Saturation : Units.Saturation) is
      use type Units.Saturation;
    begin
      if Saturation /= The_Saturation then
        The_Saturation := Saturation;
        Is_Changed := True;
      end if;
    end Set_Saturation;


    procedure Start_Sequence (Sequence   : out Natural;
                              Tones      : out Units.Tones;
                              Saturation : out Units.Saturation) is
    begin
      The_Sequence := @ + 1;
      Is_Receiving := True;
      Is_Available := False;
      Is_Changed := False;
      Sequence := The_Sequence;
      Tones := The_Tones;
      Saturation := The_Saturation;
    end Start_Sequence;


    function Is_Actual_Sequence (Sequence : Natural) return Boolean is
    begin
      return Sequence = The_Sequence;
    end Is_Actual_Sequence;


    procedure Picture_Received (Sequence : Natural) is
    begin
      if Is_Receiving and then Sequence = The_Sequence then
        Is_Available := True;
      end if;
    end Picture_Received;


    procedure Invalidate is
    begin
      Is_Receiving := False;
      Is_Available := False;
      Is_Changed := False;
    end Invalidate;


    procedure Disable_If_Current (Sequence :     Natural;
                                  Disabled : out Boolean) is
    begin
      Disabled := Sequence = The_Sequence;
      if Disabled then
        Invalidate;
      end if;
    end Disable_If_Current;


    procedure Take (Sequence   : out Natural;
                    Tones      : out Units.Tones;
                    Saturation : out Units.Saturation;
                    Changed    : out Boolean) is
    begin
      Sequence := The_Sequence;
      Tones := The_Tones;
      Saturation := The_Saturation;
      Changed := Is_Available and Is_Changed;
      if Changed then
        Is_Changed := False;
      end if;
    end Take;


    procedure Availability (Handler   : out Rendering.Availability_Handler;
                            Available : out Boolean) is
    begin
      Available := Is_Available;
      Handler := null;
      if Is_Available /= Was_Available then
        Was_Available := Is_Available;
        Handler := The_Handler;
      end if;
    end Availability;

  end Parameters;


  procedure Define (Handler : not null Rendering.Availability_Handler) is
  begin
    Parameters.Set_Handler (Handler);
  end Define;


  procedure Set (Tones : Units.Tones) is
  begin
    Parameters.Set_Tones (Tones);
  end Set;


  procedure Set (Saturation : Units.Saturation) is
  begin
    Parameters.Set_Saturation (Saturation);
  end Set;


  procedure New_Sequence (Sequence   : out Natural;
                          Tones      : out Units.Tones;
                          Saturation : out Units.Saturation) is
  begin
    Parameters.Start_Sequence (Sequence, Tones, Saturation);
  end New_Sequence;


  function Is_Current (Sequence : Natural) return Boolean is
  begin
    return Parameters.Is_Actual_Sequence (Sequence);
  end Is_Current;


  procedure Received (Sequence : Natural) is
  begin
    Parameters.Picture_Received (Sequence);
  end Received;


  procedure Disable is
  begin
    Parameters.Invalidate;
  end Disable;


  procedure Update is

    Handler    : Rendering.Availability_Handler;
    Available  : Boolean;
    Sequence   : Natural;
    Tones      : Units.Tones;
    Saturation : Units.Saturation;
    Changed    : Boolean;

    use type Rendering.Availability_Handler;

    procedure Update_Availability is
    begin
      Parameters.Availability (Handler, Available);
      if Handler /= null then
        Handler (Available);
      end if;
    end Update_Availability;

    procedure Failed (Message : String) is
      Disabled : Boolean;
    begin
      Parameters.Disable_If_Current (Sequence, Disabled);
      if Disabled then
        Update_Availability;
        Log.Error (Message);
        User.Show_Error (Message);
      end if;
    end Failed;

  begin
    Update_Availability;
    Parameters.Take (Sequence, Tones, Saturation, Changed);
    if Changed then
      Picture.Set_Rendering_Parameters (Sequence, Tones, Saturation);
    end if;
  exception
  when Picture.Processor_Not_Connected =>
    Failed ("Picture processor not connected.");
  when Picture.Processor_Failed =>
    Failed ("Picture processing failed.");
  end Update;

end Targets.Data;
