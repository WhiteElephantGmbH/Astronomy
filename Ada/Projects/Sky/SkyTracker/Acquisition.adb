-- *********************************************************************************************************************
-- *                            (c) 2026 by White Elephant GmbH, Schaffhausen, Switzerland                             *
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

with Acquisition.Parameter;
with Angle;
with Camera;
with File;
with Feeder;
with Picture;
with Renderer;
with Set_Of;
with Stellarium;
with Targets;
with Text;
with Url_Names;
with User;

package body Acquisition is

  function Enabled return Boolean is (Is_Enabled);

  protected Selection is
    procedure Initialize (Item : Camera_Settings);
    procedure Change_Exposure (Item : Exposure.Item);
    procedure Change_Sensitivity (Item : Sensitivity.Item);
    function Snapshot return Camera_Settings;
  private
    The_Settings : Camera_Settings;
  end Selection;


  protected body Selection is

    procedure Initialize (Item : Camera_Settings) is
    begin
      The_Settings := Item;
    end Initialize;


    procedure Change_Exposure (Item : Exposure.Item) is
    begin
      The_Settings.Exposure_Time := Item;
    end Change_Exposure;


    procedure Change_Sensitivity (Item : Sensitivity.Item) is
    begin
      The_Settings.Sensitivity_Value := Item;
    end Change_Sensitivity;


    function Snapshot return Camera_Settings is (The_Settings);

  end Selection;


  procedure Define (Item : Camera_Settings) is
  begin
    Selection.Initialize (Item);
  end Define;


  procedure Set (Item : Exposure.Item) is
  begin
    Selection.Change_Exposure (Item);
  end Set;


  procedure Set (Item : Sensitivity.Item) is
  begin
    Selection.Change_Sensitivity (Item);
  end Set;


  function Selected_Settings return Camera_Settings is (Selection.Snapshot);


  type Action is (Shutdown, End_Sequence, Start_Sequence, Evaluate_Plate, Update_Sequence);

  package Actions is new Set_Of (Action);

  use type Actions.Set;

  type Sequence_Parameters is record
    Mode      : Taking_Mode := Lights;
    Target    : Name.Id := Name.No_Id;
    Direction : Space.Direction := Space.Unknown_Direction;
  end record;

  type Plate_Data is record
    Sequence : Units.Sequence_Number := 0;
    Index    : Natural := 0;
    Item     : Units.Plate_Information;
  end record;

  protected Requests is

    procedure Request_Start (Item : Sequence_Parameters);
    procedure Report_Mount (Item : Mount_State);
    procedure Report_Plate (Item : Plate_Data);
    procedure Queue_Centering (Item : Centering_Request; Accepted : out Boolean);
    procedure Get_Centering (Item : out Centering_Request);
    procedure Complete_Centering;
    procedure Signal_End;
    procedure Request_Shutdown;

    entry Next (Item : out Action);
    entry Await_Idle;
    entry Await_Shutdown;

    function Current return Information;
    function Parameters return Sequence_Parameters;
    procedure Take_Plate (Item : out Plate_Data);
    function Can_Capture return Boolean;

    procedure Change_State (Item : Operation_State);
    procedure Complete;
    procedure Complete_Shutdown;

  private
    The_Information : Information;
    The_Parameters  : Sequence_Parameters;
    The_Plate       : Plate_Data;
    The_Mount       : Mount_State := Unavailable;
    The_Centering   : Centering_Request;

    Pending     : Actions.Set := Actions.Empty;
    Is_Shutdown : Boolean := False;

  end Requests;


  protected body Requests is

    procedure Request_Start (Item : Sequence_Parameters) is
    begin
      if The_Information.Mode = None and then not (Shutdown < Pending) then
        The_Parameters := Item;
        The_Information := (Item.Mode, Preparing);
        Pending := @ + Start_Sequence;
      end if;
    end Request_Start;


    procedure Report_Mount (Item : Mount_State) is
    begin
      The_Mount := Item;
      if The_Information.Mode /= None then
        if Item = Unavailable then
          Pending := @ + End_Sequence;
        else
          Pending := @ + Update_Sequence;
        end if;
      end if;
    end Report_Mount;


    procedure Report_Plate (Item : Plate_Data) is
      use type Units.Sequence_Number;
    begin
      if The_Information.Mode = Lights and then The_Information.State in Ready | Capturing | Sending then
        if Item.Sequence < The_Plate.Sequence or else
          (Item.Sequence = The_Plate.Sequence and then Item.Index <= The_Plate.Index)
        then
          return;
        end if;
        The_Plate := Item;
        Pending := @ + Evaluate_Plate;
      end if;
    end Report_Plate;


    procedure Queue_Centering (Item : Centering_Request; Accepted : out Boolean) is
    begin
      Accepted := Can_Capture;
      if Accepted then
        The_Centering := Item;
        The_Information.State := Centering;
      end if;
    end Queue_Centering;


    procedure Get_Centering (Item : out Centering_Request) is
    begin
      Item := (others => <>);
      if The_Information.State = Centering and then The_Mount = Tracking and then
        not (End_Sequence < Pending) and then not (Shutdown < Pending)
      then
        Item := The_Centering;
        The_Centering := (others => <>);
      end if;
    end Get_Centering;


    procedure Complete_Centering is
    begin
      if The_Information.State = Centering then
        Change_State (Ready);
      end if;
    end Complete_Centering;


    procedure Signal_End is
    begin
      if The_Information.Mode /= None then
        Pending := @ + End_Sequence;
      end if;
    end Signal_End;


    procedure Request_Shutdown is
    begin
      Pending := @ + Shutdown;
    end Request_Shutdown;


    entry Next (Item : out Action)
      when not Actions.Is_Empty (Pending) is
    begin
      Item := Action'first;
      while not (Item < Pending) loop
        Item := Action'succ(Item);
      end loop;
      if Item not in Shutdown | Evaluate_Plate then
        Pending := @ - Item;
      end if;
    end Next;


    entry Await_Idle when The_Information.Mode = None is
    begin
      null;
    end Await_Idle;


    entry Await_Shutdown when Is_Shutdown is
    begin
      null;
    end Await_Shutdown;


    function Current return Information is
    begin
      return The_Information;
    end Current;

    function Parameters return Sequence_Parameters is
    begin
      return The_Parameters;
    end Parameters;

    procedure Take_Plate (Item : out Plate_Data) is
    begin
      Item := The_Plate;
      Pending := @ - Evaluate_Plate;
    end Take_Plate;

    function Can_Capture return Boolean is
    begin
      return The_Mount = Tracking and then The_Information.State = Ready and then
             not (End_Sequence < Pending) and then not (Shutdown < Pending) and then
             not (Evaluate_Plate < Pending);
    end Can_Capture;


    procedure Change_State (Item : Operation_State) is
    begin
      The_Information.State := Item;
      if Item = Ready then
        -- The next capture requires a fresh mount information update.
        Pending := @ - Update_Sequence;
      end if;
    end Change_State;


    procedure Complete is
    begin
      The_Information := (others => <>);
      The_Plate := (others => <>);
      The_Centering := (others => <>);
      Pending := (if Shutdown < Pending then +Shutdown else Actions.Empty);
    end Complete;


    procedure Complete_Shutdown is
    begin
      Is_Shutdown := True;
    end Complete_Shutdown;

  end Requests;


  task type Control;

  The_Control : access Control;


  procedure Start is
  begin
    Renderer.Start;
    The_Control := new Control;
  end Start;


  procedure Start_Taking (Item      : Taking_Mode;
                          Target    : Name.Id;
                          Direction : Space.Direction) is
  begin
    if The_Control = null then
      raise Program_Error;
    end if;
    Requests.Request_Start ((Item, Target, Direction));
  end Start_Taking;


  procedure Update_Mount (Item : Mount_State) is
  begin
    Requests.Report_Mount (Item);
  end Update_Mount;


  procedure Take_Centering (Item : out Centering_Request) is
  begin
    Requests.Get_Centering (Item);
  end Take_Centering;


  procedure Centered is
  begin
    Requests.Complete_Centering;
  end Centered;


  procedure Received (Sequence : Units.Sequence_Number;
                      Index    : Units.Picture_Number;
                      Item     : Units.Plate_Information) is
  begin
    if Renderer.Is_Current (Sequence) then
      Log.Write ("Received plate solution for light" & Index'image & ": "
                 & Space.Image_Of (Space.Direction_Of (Ra => Item.Ra, Dec => Item.Dec)));
      Log.Write ("Received plate rotation: " & Text.Trimmed (Item.Rotation'image));
      Requests.Report_Plate ((Sequence, Natural(Index), Item));
    end if;
  end Received;


  function Actual return Information is (Requests.Current);

  function Active return Boolean is (Actual.Mode /= None);


  procedure Request_End is
  begin
    Requests.Signal_End;
  end Request_End;


  procedure End_Taking is
  begin
    Request_End;
    Requests.Await_Idle;
  end End_Taking;


  procedure Finish is
  begin
    if The_Control /= null then
      Requests.Request_Shutdown;
      Requests.Await_Shutdown;
      Renderer.Finish;
      The_Control := null;
    end if;
  end Finish;


  task body Control is

    Pending_Centering : Centering_Request;
    Centered_Through  : Natural := 0;

    procedure Cleanup (Abort_Rendering : Boolean := False) is
      State : constant Operation_State := Actual.State;
    begin
      Log.Write ("End sequence: " & Actual.Mode'image);
      Requests.Change_State (Ending);
      if State = Capturing then
        Camera.Stop;
      end if;
      if Abort_Rendering then
        Renderer.Abort_Sequence;
      else
        Feeder.Stop_Taking;
      end if;
      if Picture.Exists then
        Picture.Delete;
      end if;
      Requests.Complete;
    end Cleanup;


    procedure Failed (Message : String; Abort_Rendering : Boolean := False) is
    begin
      Cleanup (Abort_Rendering);
      User.Show_Error (Message);
    end Failed;


    procedure Prepare is
      Sequence : constant Sequence_Parameters := Requests.Parameters;
    begin
      Log.Write ("Start sequence: " & Sequence.Mode'image);
      Pending_Centering := (others => <>);
      Centered_Through := 0;
      if not Targets.Defined_Camera then
        Failed ("Camera not available.");
        return;
      end if;
      case Sequence.Mode is
      when Lights =>
        Feeder.Define_Lights_Simulation (Sequence.Target);
        Renderer.New_Sequence (Sequence.Target, Sequence.Direction);
      when Darks =>
        Feeder.Start_Taking_Darks (Sequence.Target, Sequence.Direction);
        Feeder.Define_Darks_Simulation;
      when Flats =>
        Feeder.Start_Taking_Flats;
        Feeder.Define_Flats_Simulation;
      end case;
      Requests.Change_State (Ready);
    exception
    when Stellarium.Not_Found =>
      Failed ("Camera " & Camera.Model_Image & " not defined in Stellarium.");
    end Prepare;


    procedure Capture is
      Accepted : Boolean;
    begin
      if Requests.Can_Capture then
        if Space.Direction_Is_Known (Pending_Centering.Desired) then
          Requests.Queue_Centering (Pending_Centering, Accepted);
          if Accepted then
            Centered_Through := Feeder.Picture_Count;
            Pending_Centering := (others => <>);
            Log.Write ("Centering requested");
          end if;
          return;
        end if;
        if Actual.Mode /= Darks and then Feeder.Is_Simulated and then
          not File.Exists (Feeder.Simulated_Filename)
        then
          if Actual.Mode = Lights then
            Log.Write ("End of simulation");
            Cleanup;
          else
            Failed ("Not enough simulated flat pictures.");
          end if;
          return;
        end if;
        Requests.Change_State (Capturing);
        Camera.Capture (Picture.Filename, Feeder.Taking_Exposure, Feeder.Taking_Sensitivity);
      end if;
    end Capture;


    procedure Send_Picture is
      Is_Last : Boolean := False;
    begin
      Requests.Change_State (Sending);
      case Actual.Mode is
      when Lights =>
        Feeder.Take_Next_Light;
      when Darks =>
        Is_Last := Feeder.Taking_Next_Dark_Was_Last;
      when Flats =>
        Is_Last := Feeder.Taking_Next_Flat_Was_Last;
      when None =>
        raise Program_Error;
      end case;
      if Is_Last then
        Cleanup;
      else
        Requests.Change_State (Ready);
      end if;
    end Send_Picture;


    procedure Update is
      Camera_State : constant Camera.Status := Camera.Actual_Information.State;
      use type Camera.Status;
    begin
      if Active then
        if Camera_State = Camera.Failed then
          Failed (Camera.Error_Message);
        else
          case Actual.State is
          when Ready =>
            Capture;
          when Capturing =>
            if Camera_State = Camera.Idle and then Picture.Exists then
              Send_Picture;
            end if;
          when others =>
            null;
          end case;
        end if;
      end if;
    end Update;


    procedure Evaluate is

      Plate    : Plate_Data;
      Sequence : constant Sequence_Parameters := Requests.Parameters;

      use type Name.Object_Kind;
      use type Angle.Degrees;

      procedure Update_Rotation is
      begin
        if Stellarium.Has_Remote_Control then
          Stellarium.Set_Camera_Rotation (Plate.Item.Rotation);
        end if;
      exception
      when Stellarium.Operation_Failed =>
        Log.Warning ("Cannot set Stellarium camera rotation");
      end Update_Rotation;

    begin -- Evaluate
      Requests.Take_Plate (Plate);
      if Actual.Mode /= Lights or else not Renderer.Is_Current (Plate.Sequence) then
        return;
      end if;
      Update_Rotation;
      if Plate.Index <= Centered_Through or else not Name.Exists (Sequence.Target) or else
        Name.Kind_Of (Sequence.Target) /= Name.Sky_Object
      then
        return;
      end if;
      declare
        Desired  : constant Space.Direction := Targets.J2000_Direction_Of (Sequence.Target);
        Measured : constant Space.Direction := Space.Direction_Of (Ra => Plate.Item.Ra, Dec => Plate.Item.Dec);
      begin
        if Space.Direction_Is_Known (Desired) then
          declare
            Offset : constant Angle.Degrees := Space.Angle_Between (Desired, Measured);
            Limit  : constant Angle.Degrees := Parameter.Centering_Limit;
          begin
            Log.Write ("Center offset for light" & Plate.Index'image & ": " & Angle.Image_Of (Angle."+" (Offset)));
            Pending_Centering := (others => <>);
            if Limit > 0.0 and then Offset > Limit then
              if Offset > Maximum_Centering_Offset then
                Log.Warning ("Centering offset too large");
              else
                Pending_Centering := (Sequence.Target, Desired, Measured);
              end if;
            end if;
          end;
        end if;
      end;
    end Evaluate;

    The_Action : Action;

  begin -- Control
    Log.Write ("start");
    loop
      Requests.Next (The_Action);
      begin
        case The_Action is
        when Start_Sequence =>
          Prepare;
        when Update_Sequence =>
          Update;
        when Evaluate_Plate =>
          Evaluate;
        when End_Sequence =>
          Cleanup;
        when Shutdown =>
          if Active then
            Cleanup;
          end if;
          exit;
        end case;
      exception
      when Feeder.Server_Not_Connected =>
        Failed ("SkyServer not connected.", Abort_Rendering => True);
      when Feeder.Server_Request_Rejected =>
        Failed ("SkyServer rejected the request.", Abort_Rendering => True);
      when Feeder.Server_Failed =>
        Failed ("SkyServer processing failed.", Abort_Rendering => True);
      when Feeder.Flats_Not_Available =>
        Failed (Url_Names.Response_Flat_Not_Available, Abort_Rendering => True);
      when Feeder.Darks_Not_Available =>
        Failed (Url_Names.Response_Dark_Not_Available, Abort_Rendering => True);
      when Feeder.Camera_Not_Covered =>
        Failed (Url_Names.Response_Camera_Not_Covered);
      end;
    end loop;
    Log.Write ("end");
    Requests.Complete_Shutdown;
  exception
  when Occurrence: others =>
    Log.Termination (Occurrence);
  end Control;

end Acquisition;
