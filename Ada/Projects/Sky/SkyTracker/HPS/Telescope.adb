-- *********************************************************************************************************************
-- *                       (c) 2022 .. 2026 by White Elephant GmbH, Schaffhausen, Switzerland                          *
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

with Ada.Real_Time;
with Astro;
with Camera;
with Clock;
with File;
with Focus;
with Focuser.HPS;
with Focuser_Client;
with Input;
with Picture.Feeder;
with Renderer;
with Stellarium;
with Sun;
with Targets;
with Traces;
with Url_Names;
with User.HPS;
with Weather;

package body Telescope is

  package Log is new Traces ("Telescope");

  package RT renames Ada.Real_Time;

  subtype Command is Input.Mount_Command;

  use all type Input.Command;

  task type Control_Task is

    entry Align;

    entry Go_To;

    entry Start_New_Model;

    entry View;

    entry Take_Darks;

    entry Take_Flats;

    entry End_Taking;

    entry Park;

    entry Prepare_Tle;

    entry Start_Auto_Focus;

    entry Stop;

    entry Unpark;

    entry Execute (The_Command : Command);

    entry Get (The_Data : out Data);

    entry Close;

  end Control_Task;


  type Control_Access is access Control_Task;

  Control : Control_Access;

  Signal_Information_Update : Information_Update_Handler;


  procedure Execute (The_Command : Input.Command) is
  begin
    case The_Command is
    when Input.Mount_Command =>
      Control.Execute (The_Command);
    when Go_Back =>
      User.Perform_Goto;
    when Stop =>
      User.Perform_Stop;
    end case;
  end Execute;


  procedure Start (Update_Handler : Information_Update_Handler) is
  begin
    Camera.Start;
    if Focuser_Client.Server_Exists then
      Focus.Start (Focuser.HPS.New_Device, Ten_Micron.Is_Simulation_Mode);
    end if;
    if Picture.Processing_Enabled then
      Renderer.Start;
    end if;
    Input.Open (Execute'access);
    Signal_Information_Update := Update_Handler;
    Control := new Control_Task;
  end Start;


  procedure Align is
  begin
    Control.Align;
  end Align;


  procedure Go_To is
  begin
    Control.Go_To;
  end Go_To;


  procedure Start_New_Model is
  begin
    Control.Start_New_Model;
  end Start_New_Model;


  procedure View is
  begin
    Control.View;
  end View;


  procedure Take_Darks is
  begin
    Control.Take_Darks;
  end Take_Darks;


  procedure Take_Flats is
  begin
    Control.Take_Flats;
  end Take_Flats;


  procedure End_Taking is
  begin
    Control.End_Taking;
  end End_Taking;


  procedure Prepare_Tle is
  begin
    Control.Prepare_Tle;
  end Prepare_Tle;


  procedure Park is
  begin
    Control.Park;
  end Park;


  procedure Start_Auto_Focus is
  begin
    Control.Start_Auto_Focus;
  end Start_Auto_Focus;


  procedure Stop is
  begin
    Control.Stop;
  end Stop;


  procedure Unpark is
  begin
    Control.Unpark;
  end Unpark;


  Next_Id            : Name.Id;
  Next_Get_Direction : Get_Space_Access := null;
  The_Next_Star      : Space.Direction;


  function Target_Kind return Ten_Micron.Target_Kind is
  begin
    if Name.Is_Known (Next_Id) then
      case Name.Kind_Of (Next_Id) is
      when Name.Axis_Position =>
        return Ten_Micron.Axis_Position;
      when Name.Near_Earth_Object =>
        return Ten_Micron.Near_Earth_Object;
      when Name.Solar_Object =>
        return Ten_Micron.Solar_Object;
      when others =>
        return Ten_Micron.Other_Targets;
      end case;
    else
      return Ten_Micron.Other_Targets;
    end if;
  end Target_Kind;


  procedure Define_Space_Access (Get_Direction : Get_Space_Access;
                                 The_Id        : Name.Id) is
  begin
    Next_Id := The_Id;
    Next_Get_Direction := Get_Direction;
  end Define_Space_Access;


  function Actual_Target_Direction return Space.Direction is
  begin
    if User.HPS.In_Setup_Mode and then Space.Direction_Is_Known (The_Next_Star) then
      return The_Next_Star;
    elsif Next_Get_Direction = null then
      return Space.Unknown_Direction;
    else
      return Next_Get_Direction (Next_Id, Time.Universal);
    end if;
  end Actual_Target_Direction;


  function Tracking_Rate_Factors return Ten_Micron.Tracking_Rate_Factors is
    Time_Delta     : constant Time.Ut := 100.0;
    Time_Now       : constant Time.Ut := Time.Universal;
    The_Increments : Space.Direction;
    The_Dec_Delta  : Angle.Degrees;
    The_Ra_Delta   : Angle.Degrees;
    use type Angle.Signed;
    use type Space.Direction;
    use type Time.Ut;
    use type Angle.Degrees;
    The_Factors : Ten_Micron.Tracking_Rate_Factors;
  begin
    The_Increments := Next_Get_Direction (Next_Id, Time_Now + Time_Delta);
    The_Increments := @ - Next_Get_Direction (Next_Id, Time_Now);
    if Space.Direction_Is_Known (The_Increments) then
      The_Dec_Delta := +Angle.Signed'(+Space.Dec_Of (The_Increments));
      The_Dec_Delta := @ / Angle.Degrees(Time_Delta) * 3600.0;
      The_Ra_Delta := +Angle.Signed'(+Space.Ra_Of (The_Increments));
      The_Ra_Delta := @ / Angle.Degrees(Time_Delta) * 3600.0;
      The_Factors.Dec := Ten_Micron.Tracking_Rate_Factor(The_Dec_Delta / Astro.Sideral_Rate);
      The_Factors.Ra := Ten_Micron.Tracking_Rate_Factor(The_Ra_Delta / Astro.Sideral_Rate);
    end if;
    return The_Factors;
  end Tracking_Rate_Factors;


  function Information return Data is
    The_Data : Data;
  begin
    Control.Get (The_Data);
    return The_Data;
  end Information;


  procedure Close is
  begin
    Control.Close;
  end Close;


  task body Control_Task is

    Time_Update_Interval : constant RT.Time_Span := RT.Minutes(10);

    The_Mode : Operation_Mode := Normal;

    type Phase is (First_Capture, Solving, Centering, First_Take, Capture, Taking);

    The_Phase : Phase;

    Processing_Is_Enabled : Boolean := False;

    The_Information : Ten_Micron.Information;

    The_Picture_Direction : Space.Direction;
    The_Picture_Lmst      : Time.Value;

    type Timer_State is (Stopped, Increasing, Decreasing);

    The_Timer_State : Timer_State := Stopped;

    The_Start_Time : RT.Time;
    The_Delta_Time : Units.Time_Offset := 0.0;

    The_Next_Update_Time : RT.Time := RT.Clock;


    function Target_Is_Sun return Boolean is (Name.Is_Sun (Next_Id));

    function Is_Taking return Boolean is (The_Mode in Acquiring | Taking_Darks | Taking_Flats);


    function Sun_Not_In_Limit_Distance return Boolean is
    begin
      return Sun.Is_Not_In_Limit_Distance (To_Direction => The_Information.Direction);
    end Sun_Not_In_Limit_Distance;


    function "-" (Left, Right : RT.Time) return Duration is
      use type RT.Time;
    begin
      return RT.To_Duration (Left - Right);
    end "-";


    procedure Update_Offset (Now         : RT.Time;
                             Time_Change : Duration) is
      Offset : Units.Time_Offset;
      use type Units.Time_Offset;
    begin
      The_Start_Time := Now;
      Offset := Units.Time_Offset(Time_Change / 200.0);
      if Ten_Micron.Updated (Offset) then
        The_Delta_Time := @ + Offset;
        The_Start_Time := Now;
      end if;
    exception
    when others =>
      null;
    end Update_Offset;


    procedure Update_Time_Delta is
      Now : constant RT.Time := RT.Clock;
    begin
      if The_Information.Status in Transit_State | Following then
        case The_Timer_State is
        when Increasing =>
          Update_Offset (Now, Now - The_Start_Time);
        when Decreasing =>
          Update_Offset (Now, The_Start_Time - Now);
        when Stopped =>
          null;
        end case;
      else
        The_Timer_State := Stopped;
        The_Delta_Time := 0.0;
      end if;
    end Update_Time_Delta;


    function Is_Satellite return Boolean is
    begin
      if The_Information.Status in Transit_State | Following then
        return True;
      end if;
      The_Delta_Time := 0.0;
      return False;
    end Is_Satellite;


    procedure Start_Increase_Time is
    begin
      if Is_Satellite then
        The_Timer_State := Increasing;
        The_Start_Time := RT.Clock;
      end if;
    end Start_Increase_Time;


    procedure Start_Decrease_Time is
    begin
      if Is_Satellite then
        The_Timer_State := Decreasing;
        The_Start_Time := RT.Clock;
      end if;
    end Start_Decrease_Time;


    procedure End_Change_Time is
    begin
      if Is_Satellite then
        Update_Time_Delta;
        The_Timer_State := Stopped;
      end if;
    end End_Change_Time;


    procedure Get_Information is
    begin
      Ten_Micron.Startup_If_Disconnected;
      The_Information := Ten_Micron.Get;
      if The_Information.Status /= Disconnected and then User.HPS.In_Setup_Mode then
        Alignment.Update_Info;
      end if;
    end Get_Information;


    procedure Perform_Stop is
    begin
      User.Perform_Stop;
    end Perform_Stop;


    procedure Show_Error_And_Stop (Message : String) is
    begin
      User.Show_Error (Message);
      Perform_Stop;
    end Show_Error_And_Stop;


    procedure Cleanup is
    begin
      Picture.Feeder.Stop_Taking;
      if Picture.Exists then
        Picture.Delete;
      end if;
      The_Mode := Normal;
    end Cleanup;


    procedure Stop_Capture_Or_Solving is
    begin
      case The_Phase is
      when Solving | Taking =>
        Camera.Stop;
        Ten_Micron.End_Capturing;
      when Centering =>
        Picture.Stop_Solving;
        Ten_Micron.End_Solving;
      when First_Capture | First_Take | Capture =>
        null;
      end case;
    end Stop_Capture_Or_Solving;


    procedure Stop_Photography is
    begin
      if Is_Taking then
        Stop_Capture_Or_Solving;
        Cleanup;
      end if;
    end Stop_Photography;


    procedure Show_Error_And_End (Message : String) is
    begin
      Stop_Photography;
      User.Show_Error (Message);
    end Show_Error_And_End;


    function Defined_Camera (For_Taking : Boolean := False) return Boolean is

      procedure Report_Error (Message : String) is
      begin
        if For_Taking then
          Show_Error_And_End (Message);
        else
          Show_Error_And_Stop (Message);
        end if;
      end Report_Error;

    begin
      if Targets.Defined_Camera then
        return True;
      else
        Report_Error ("Camera not available.");
        return False;
      end if;
    exception
    when Stellarium.Not_Found =>
      Report_Error ("Camera " & Camera.Model_Image & " not defined in Stellarium.");
      return False;
    end Defined_Camera;


    function Defined_Acquisition return Boolean is
    begin
      if Defined_Camera (For_Taking => True) then
        if Picture.Acquisition_Available (Camera.Actual_Model) then
          return True;
        end if;
        Show_Error_And_End ("Acquisition parameters not configured for " & Camera.Model_Image & ".");
      end if;
      return False;
    end Defined_Acquisition;


    function Solve_Picture return Boolean is
    begin
      if Picture.Is_Simulated then
        Log.Warning ("solve simulated picture: " & Picture.Simulated_Filename);
        File.Copy (Picture.Simulated_Filename, Picture.Filename);
        Time.Wait (0.3);
      end if;
      if not Picture.Solve (Actual_Target_Direction) then
        Log.Warning ("solve picture not started");
        return False;
      end if;
      return True;
    exception
    when Picture.Not_Solved =>
      Log.Warning ("solve picture terminated");
      return False;
    when Item: others =>
      Log.Error ("solve picture failed");
      Log.Termination (Item);
      return False;
    end Solve_Picture;


    procedure Update_Time_And_Weather_Data is
      use type RT.Time;
    begin
      if The_Next_Update_Time < RT.Clock then
        The_Next_Update_Time := RT.Clock + Time_Update_Interval;
        Clock.Define_Time;
        if Weather.Requested then
          Ten_Micron.Define (Weather.Air_Pressure);
          Ten_Micron.Define (Weather.Temperature);
        end if;
      end if;
    end Update_Time_And_Weather_Data;


    procedure Set_Sideral_Rates is
    begin
      Ten_Micron.Set_Tracking_Rates;
    end Set_Sideral_Rates;


    procedure Error_Not_Solved is
    begin
      Show_Error_And_End ("Picture not solved.");
    end Error_Not_Solved;


    procedure Perform (Action : not null access procedure) is
    begin
      begin
        Action.all;
      exception
      when others =>
        Renderer.Abort_Sequence ;
        raise;
      end;
    exception
    when Picture.Processor_Not_Connected =>
      Show_Error_And_End ("Picture processor not connected.");
    when Picture.Processor_Failed =>
      Show_Error_And_End ("Picture processing failed.");
    when Picture.Flats_Not_Available =>
      Show_Error_And_End (Url_Names.Response_Flat_Not_Available);
    when Picture.Darks_Not_Available =>
      Show_Error_And_End (Url_Names.Response_Dark_Not_Available);
    when Picture.Acquisition_Not_Configured =>
      Show_Error_And_End ("Acquisition parameters not configured.");
    end Perform;


    procedure Start_Taking_Flats is
    begin
      Picture.Feeder.Start_Taking_Flats;
      The_Mode := Taking_Flats;
      The_Phase := Capture;
      Picture.Define_Flats_Simulation;
    end Start_Taking_Flats;


    procedure Take_Next_Flat is
    begin
      if Picture.Feeder.Taking_Next_Flat_Was_Last then
        Cleanup;
      end if;
    end Take_Next_Flat;


    procedure Start_Taking_Darks is
    begin
      Picture.Feeder.Start_Taking_Darks (Next_Id, Actual_Target_Direction);
      The_Mode := Taking_Darks;
      The_Phase := Capture;
      Picture.Define_Darks_Simulation;
    end Start_Taking_Darks;


    procedure Take_Next_Dark is
    begin
      if Picture.Feeder.Taking_Next_Dark_Was_Last then
        Cleanup;
      end if;
    end Take_Next_Dark;


    procedure Start_Taking_Lights is
    begin
      Renderer.New_Sequence (Next_Id, Actual_Target_Direction);
      Ten_Micron.Start_Capturing;
      Camera.Capture (Picture.Filename,
                      Picture.Feeder.Taking_Exposure,
                      Picture.Feeder.Taking_Sensitivity);
      The_Phase := Taking;
    end Start_Taking_Lights;


    procedure Update_Handling is

      procedure Update_Camera_At_Selection is
        use type Angle.Value;
      begin
        if Camera.Available then
          Processing_Is_Enabled := Picture.Processing_Enabled and then
                                   Space.Angle_Between (Targets.Stellarium_Direction, The_Information.Direction,
                                                        Smaller_Than => +Angle.One_Minute);
        else
          Processing_Is_Enabled := False;
        end if;
      end Update_Camera_At_Selection;


      procedure Check_Camera_Error is
        use type Camera.Status;
      begin
        if Camera.Actual_Information.State = Camera.Failed then
          if Is_Taking then
            Show_Error_And_End (Camera.Error_Message);
          else
            Show_Error_And_Stop (Camera.Error_Message);
          end if;
        end if;
      end Check_Camera_Error;


      use type Camera.Status;

    begin -- Update_Handling
      Targets.Detect_Camera_First_Time;
      Get_Information;
      Update_Time_Delta;
      case The_Information.Status is
      when Positioned =>
        Update_Time_And_Weather_Data;
      when Tracking =>
        Update_Camera_At_Selection;
        case The_Mode is
        when Acquiring =>
          case The_Phase is
          when First_Capture =>
            Ten_Micron.Start_Capturing;
            Camera.Capture (Picture.Filename);
            The_Phase := Solving;
          when First_Take =>
            Perform (Start_Taking_Lights'access);
          when Capture =>
            Ten_Micron.Start_Capturing;
            Camera.Capture (Picture.Filename,
                            Picture.Feeder.Taking_Exposure,
                            Picture.Feeder.Taking_Sensitivity);
            The_Phase := Taking;
          when others =>
            null;
          end case;
        when Building_Pointing_Model =>
          case The_Phase is
          when Capture =>
            Ten_Micron.Start_Capturing;
            Camera.Capture (Picture.Filename);
            The_Phase := Taking;
          when others =>
            null;
          end case;
        when Taking_Darks | Taking_Flats =>
          case The_Phase is
          when Capture =>
            Ten_Micron.Start_Capturing;
            Camera.Capture (Picture.Filename,
                            Picture.Feeder.Taking_Exposure,
                            Picture.Feeder.Taking_Sensitivity);
            The_Phase := Taking;
          when others =>
            null;
          end case;
        when others =>
          if not Ten_Micron.Is_Simulation_Mode and then Target_Is_Sun and then not Sun_Not_In_Limit_Distance then
            User.Perform_Goto;
          end if;
        end case;
        Check_Camera_Error;
      when Capturing =>
        case The_Mode is
        when Acquiring =>
          case The_Phase is
          when Solving =>
            if Camera.Actual_Information.State = Camera.Idle and then Picture.Exists and then Solve_Picture then
              Ten_Micron.Start_Solving;
              The_Phase := Centering;
            else
              Check_Camera_Error;
            end if;
          when Taking =>
            if Camera.Actual_Information.State = Camera.Idle and then Picture.Exists then
              Ten_Micron.End_Capturing;
              The_Phase := Capture;
              Perform (Picture.Feeder.Take_Next_Light'access);
            else
              Check_Camera_Error;
            end if;
          when others =>
            null;
          end case;
        when Taking_Darks =>
          if Camera.Actual_Information.State = Camera.Idle and then Picture.Exists then
            Ten_Micron.End_Capturing;
            The_Phase := Capture;
            Perform (Take_Next_Dark'access);
          else
            Check_Camera_Error;
          end if;
        when Taking_Flats =>
          if Camera.Actual_Information.State = Camera.Idle and then Picture.Exists then
            Ten_Micron.End_Capturing;
            The_Phase := Capture;
            Perform (Take_Next_Flat'access);
          else
            Check_Camera_Error;
          end if;
        when Building_Pointing_Model =>
          if Camera.Actual_Information.State = Camera.Idle and then Picture.Exists and then Solve_Picture then
            Ten_Micron.Start_Solving;
            The_Phase := Solving;
          else
            Check_Camera_Error;
          end if;
        when others =>
          null;
        end case;
      when Solving =>
        case The_Mode is
        when Acquiring =>
          begin
            if Picture.Solved then
              Ten_Micron.End_Solving;
              Picture.Evaluate (Center => The_Picture_Direction,
                                Lmst   => The_Picture_Lmst);
              Stellarium.Set_Camera_Rotation (Picture.Rotation);
              Set_Sideral_Rates;
              Ten_Micron.Synch_To (The_Picture_Direction);
              The_Picture_Direction := Space.Unknown_Direction;

              Ten_Micron.Slew_To (Actual_Target_Direction, Target_Kind);
              The_Phase := First_Take;
            end if;
          exception
          when Picture.Not_Solved =>
            Ten_Micron.End_Solving;
            The_Phase := First_Take;
            Error_Not_Solved;
          end;
        when Building_Pointing_Model =>
          begin
            if Picture.Solved then
              Ten_Micron.End_Solving;
              The_Phase := Capture;
              Picture.Evaluate (Center => The_Picture_Direction,
                                Lmst   => The_Picture_Lmst);
              Alignment.Define (Direction => The_Picture_Direction,
                                Lmst      => The_Picture_Lmst,
                                Pier_Side => The_Information.Pier_Side);
              if Alignment.Align_More then
                User.Perform_Goto;
              else
                User.Perform_Stop;
              end if;
            end if;
          exception
          when Picture.Not_Solved =>
            Ten_Micron.End_Solving;
            The_Phase := Capture;
            if User.HPS.In_Setup_Mode then
              User.Perform_Goto;
            end if;
          end;
        when others =>
          raise Program_Error;
        end case;
      when Focusing =>
        if User.HPS.In_Setup_Mode then
          case Focus.Actual_State is
          when Focus.Evaluated =>
            Ten_Micron.End_Focusing;
          when Focus.Failed =>
            Ten_Micron.End_Focusing;
            User.Show_Error (Focus.Error_Message);
          when others =>
            null;
          end case;
        else
          Ten_Micron.End_Focusing;
          Focus.Stop;
        end if;
      when Stopped =>
        Cleanup;
        Update_Time_And_Weather_Data;
      when Waiting =>
        Update_Time_And_Weather_Data;
      when Disconnected =>
        Cleanup;
        Picture.Stop_Solving;
      when others =>
        null;
      end case;
      Signal_Information_Update.all;
    end Update_Handling;

    procedure Set_Tracking_Rates is
    begin
      case Target_Kind is
      when Ten_Micron.Solar_Object =>
        Ten_Micron.Set_Tracking_Rates (Tracking_Rate_Factors);
      when others =>
        Set_Sideral_Rates;
      end case;
    end Set_Tracking_Rates;

    procedure Goto_Next_Model_Star is
    begin
      The_Picture_Direction := Space.Unknown_Direction;
      The_Next_Star := Alignment.Next_Star;
      Set_Sideral_Rates;
      if Space.Direction_Is_Known (The_Next_Star) then
        The_Phase := Capture;
        Ten_Micron.Slew_To (The_Next_Star);
      else
        Ten_Micron.Stop;
      end if;
    end Goto_Next_Model_Star;

  begin -- Control_Task
    if Focuser_Client.Server_Exists then
      Focuser_Client.Initialize;
    end if;
    loop
      begin
        select
          accept Close;
          exit;
        or
          accept Align do
            if Alignment.Star_Count > 0 then
              Alignment.Generate;
            end if;
          end Align;
        or
          accept Go_To do
            Stop_Photography;
            case The_Mode is
            when Normal =>
              Set_Tracking_Rates;
              Ten_Micron.Slew_To (Actual_Target_Direction, Target_Kind);
            when Building_Pointing_Model =>
              Goto_Next_Model_Star;
            when others =>
              null;
            end case;
          end Go_To;
        or
          accept Start_New_Model do
            if not Is_Taking and then Defined_Camera then
              The_Mode := Building_Pointing_Model;
              Alignment.Clear;
              Goto_Next_Model_Star;
            end if;
          end Start_New_Model;
        or
          accept View do
            if The_Mode = Normal and then Defined_Acquisition then
              The_Mode := Acquiring;
              The_Phase := First_Capture;
              Picture.Define_Lights_Simulation (Next_Id);
            end if;
          end View;
        or
          accept Take_Darks do
            if The_Mode = Normal and then Defined_Acquisition then
              Perform (Start_Taking_Darks'access);
            end if;
          end Take_Darks;
        or
          accept Take_Flats do
            if The_Mode = Normal and then Defined_Camera (For_Taking => True) then
              Perform (Start_Taking_Flats'access);
            end if;
          end Take_Flats;
        or
          accept End_Taking do
            Stop_Photography;
          end End_Taking;
        or
          accept Prepare_Tle do
            Ten_Micron.Load_Tle (Name.Object_Of (Next_Id));
          end Prepare_Tle;
        or
          accept Park do
            Set_Sideral_Rates;
            Ten_Micron.Park;
          end Park;
        or
          accept Start_Auto_Focus do
            Set_Sideral_Rates;
            Ten_Micron.Start_Focusing;
            Focus.Evaluate;
          end Start_Auto_Focus;
        or
          accept Stop do
            if Is_Taking then
              Stop_Capture_Or_Solving;
            else
              case The_Information.Status is
              when Solving =>
                Picture.Stop_Solving;
              when Capturing =>
                Camera.Stop;
              when Focusing =>
                Focus.Stop;
              when others =>
                null;
              end case;
            end if;
            Set_Sideral_Rates;
            Ten_Micron.Stop;
            if Is_Taking then
              Cleanup;
            else
              The_Mode := Normal;
            end if;
          end Stop;
        or
          accept Unpark do
            Ten_Micron.Unpark;
            Update_Time_And_Weather_Data;
          end Unpark;
        or
          accept Execute (The_Command : Command) do
            case The_Command is
            when Move_Left =>
              Ten_Micron.Execute (Ten_Micron.Move_Left);
            when Move_Right =>
              Ten_Micron.Execute (Ten_Micron.Move_Right);
            when Move_Up =>
              Ten_Micron.Execute (Ten_Micron.Move_Up);
            when Move_Down =>
              Ten_Micron.Execute (Ten_Micron.Move_Down);
            when End_Command =>
              Ten_Micron.Execute (Ten_Micron.Move_End);
            when Spiral_Offset_Center | Spiral_Offset_Next | Spiral_Offset_Previous =>
              null; -- not implemented
            when Start_Time_Increase =>
              Start_Increase_Time;
            when Start_Time_Decrease =>
              Start_Decrease_Time;
            when End_Time_Change =>
              End_Change_Time;
            when Next_Speed =>
              Ten_Micron.Execute (Ten_Micron.Increase_Moving_Rate);
            when Previous_Speed =>
              Ten_Micron.Execute (Ten_Micron.Decrease_Moving_Rate);
            when Rotate =>
              null; -- not implemented
            end case;
          end Execute;
        or
          accept Get (The_Data : out Data) do
            The_Data := (Status             => Telescope.State(The_Information.Status),
                         Mode               => The_Mode,
                         Target_Is_Sun      => Target_Is_Sun,
                         Processing_Enabled => Processing_Is_Enabled,
                         Has_Time_Control   => Is_Satellite and not Ten_Micron.Is_Legacy,
                         To_Display => (Target_Direction => Actual_Target_Direction,
                                        Actual_Direction => The_Information.Direction,
                                        Actual_Position  => The_Information.Position,
                                        Mount_Pier_Side  => The_Information.Pier_Side,
                                        Moving_Speed     => The_Information.Moving_Speed,
                                        Universal_Time   => The_Information.Date_Time,
                                        Time_Delta       => The_Delta_Time),
                         To_Setup => (Align_Points      => Alignment.Star_Count,
                                      Alignment_Info    => Alignment.Info,
                                      Picture_Direction => The_Picture_Direction));
          end Get;
        or
          delay until Time.In_Future (0.5);
          Update_Handling;
        end select;
      exception
      when Item: others =>
        Log.Termination (Item);
      end;
    end loop;
    Input.Close;
    if Focuser_Client.Server_Exists then
      Focus.Finish;
    end if;
    if Picture.Processing_Enabled then
      Renderer.Finish;
    end if;
    Camera.Finish;
    Log.Write ("end");
  exception
  when Item: others =>
    Log.Termination (Item);
    Input.Close;
    if Focuser_Client.Server_Exists then
      Focus.Finish;
    end if;
    if Picture.Processing_Enabled then
      Renderer.Finish;
    end if;
    Camera.Finish;
  end Control_Task;

end Telescope;
