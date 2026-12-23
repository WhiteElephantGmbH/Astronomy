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
with Fits;
with Renderer;
with Siril;
with Siril_Interface;
with Traces;
with User;

package body Processor is

  package Log is new Traces ("Processor");

  package SI is new Siril_Interface ("processor");
  package Session is new Siril (SI);

  type Action is (Check_Dark, Process_Darks, Process_Flats, Start_Light_Sequence, Processing, Stop, Shutdown);


  protected Action_Handler is

    procedure Request_Dark_Check;
    function Dark_Check_Active return Boolean;
    procedure Evaluate_Darks;

    procedure Evaluate_Flats;

    procedure New_Light_Sequence;

    procedure Set_Collected (The_Index : Image.Count);

    procedure Get_Collected (The_Index : out Image.Count);

    procedure Set_Stop;

    procedure Set_Failed;

    function Has_Failed return Boolean;

    procedure Set_Shutdown;

    entry Get (Item : out Action);

    procedure Set_Stopped;

    entry Await_Stopped;

    procedure Set_Complete;

    entry Await_Completion;
    procedure Set_Dark_Complete (Result : Dark_Result);
    entry Await_Dark_Completion (Result : out Dark_Result);

  private
    The_Dark_Result     : Dark_Result;
    Is_Waiting          : Boolean := True;
    Is_Complete         : Boolean := False;
    Is_Stopped          : Boolean := False;
    Is_Failed           : Boolean := False;
    The_Action          : Action  := Processing;
    The_Collected_Count : Image.Count := 0;
    The_Processed_Count : Image.Count := 0;
  end Action_Handler;


  task Control is
    entry Start;
  end Control;


  type Log_Kind is (Normal, Warning, Error);

  procedure Show (Message : String;
                  Kind    : Log_Kind := Normal) is
  begin
    case Kind is
    when Normal =>
      Log.Write (Message);
      User.Show (Message);
    when Warning =>
      Log.Warning (Message);
      User.Show ("Warning: " & Message & "!");
    when Error =>
      Log.Error (Message);
      User.Show_Error (Message);
    end case;
  end Show;


  procedure Start is
  begin
    Control.Start;
  end Start;


  The_Darks_Parameters : Acquisition_Parameters;
  The_Darks_Count      : Image.Number;
  The_Dark_Limit       : Units.Dark_Level;

  function Check_First_Dark (Limit : Units.Dark_Level) return Dark_Result is
    Result : Dark_Result;
  begin
    The_Dark_Limit := Limit;
    Action_Handler.Request_Dark_Check;
    Action_Handler.Await_Dark_Completion (Result);
    return Result;
  end Check_First_Dark;


  function Evaluate_Darks (Parameters : Acquisition_Parameters;
                           Count      : Image.Number;
                           Limit      : Units.Dark_Level) return Dark_Result is
    Result : Dark_Result;
  begin
    Show ("Evaluate Darks");
    The_Darks_Parameters := Parameters;
    The_Darks_Count := Count;
    The_Dark_Limit := Limit;
    Action_Handler.Evaluate_Darks;
    Log.Write ("Await Completion");
    Action_Handler.Await_Dark_Completion (Result);
    if Result.Status /= Dark_Stopped then
      if Result.Status = Dark_Accepted then
        Show ("Darks Evaluated");
      end if;
      if not Image.Cleared then
        Show ("Image area not cleared !", Warning);
      end if;
    end if;
    return Result;
  end Evaluate_Darks;


  The_Flats_Filename : Text.String;

  procedure Evaluate_Flats (Filename : String) is
  begin
    Show ("Evaluate Flats");
    The_Flats_Filename := [Filename];
    Action_Handler.Evaluate_Flats;
    Log.Write ("Await Completion");
    Action_Handler.Await_Completion;
    Show ("Flats Evaluated");
    if not Image.Cleared then
      Show ("Image area not cleared !", Warning);
    end if;
  end Evaluate_Flats;


  The_Light_Parameters : Light_Parameters;

  procedure New_Sequence (Parameters : Light_Parameters) is
  begin
    Show ("New light sequence");
    Renderer.New_Sequence (Parameters.Rendering);
    Distributor.Define_Receiver (Parameters.Receiver_Address, Parameters.Receiver_Port, Parameters.Rendering.Seq);
    The_Light_Parameters := Parameters;
    Action_Handler.New_Light_Sequence;
  end New_Sequence;


  procedure Set (Index : Image.Number) is
  begin
    Show ("Set Collected" & Index'image);
    Action_Handler.Set_Collected (Index);
  end Set;


  function Failed return Boolean is (Action_Handler.Has_Failed);


  procedure Stop is
  begin
    if not Failed then
      Action_Handler.Set_Stop;
      Session.Close_Immediate;
      Action_Handler.Await_Stopped;
    end if;
  end Stop;


  procedure Shutdown is
  begin
    if Failed then
      if SI.Has_Open_Session then
        Session.Close_Immediate;
      end if;
    else
      Stop;
      Action_Handler.Set_Shutdown;
    end if;
  end Shutdown;


  Work_Directory : constant String := Image.Siril_Work_Directory;


  function Darks_Filename (Parameters : Acquisition_Parameters) return String is
  begin
    return Image.Darks_Filename (Parameters.Camera_Model'image & '_' &
                                 Parameters.Exposure_Time.Filename_Part & '_' &
                                 Parameters.Sensitivity_Value.Filename_Part);
  end Darks_Filename;


  function Available (Id             : String;
                      Filename       : String;
                      Report_Missing : Boolean) return Boolean is
  begin
    if File.Exists (Filename) then
      return True;
    elsif Report_Missing then
      Show (Id & ' ' & Filename & " not found", Warning);
    end if;
    return False;
  end Available;


  function Darks_Available (Parameters     : Acquisition_Parameters;
                            Report_Missing : Boolean := True) return Boolean is
  begin
    return Available ("Darks", Darks_Filename (Parameters), Report_Missing);
  end Darks_Available;


  function Flats_Available (Id             : String;
                            Report_Missing : Boolean := True) return Boolean is
  begin
    return Available ("Flats", Image.Flats_Filename (Id), Report_Missing);
  end Flats_Available;


  function Check_Dark_Level (Brightness : Session.Brightness) return Dark_Result is
    Level : constant Units.Dark_Level := Units.Dark_Level(Brightness);
    use type Units.Dark_Level;
  begin
    if not Action_Handler.Dark_Check_Active then
      return (others => <>);
    end if;
    Log.Write ("Dark mean:" & Level'image);
    if Level > The_Dark_Limit then
      Show ("Camera not covered", Warning);
      return (Status => Dark_Too_Bright, Level => Level);
    end if;
    return (Status => Dark_Accepted, Level => Level);
  end Check_Dark_Level;


  procedure Verify_First_Dark is
    Work_Area : constant String := Image.Cover_Work_Directory;
    Result    : Dark_Result;
  begin
    Show ("Check camera cover");
    Session.Open;
    Session.Change_Directory (Image.Collector_Directory);
    Session.Convert_Dark (Destination => Work_Area);
    Session.Load (Image.Cover_Filename);
    Result := Check_Dark_Level (Session.Mean_Brightness);
    Session.Close;
    if Result.Status = Dark_Accepted and then Action_Handler.Dark_Check_Active then
      Show ("Camera cover OK - collecting darks");
    end if;
    Action_Handler.Set_Dark_Complete (Result);
  end Verify_First_Dark;


  procedure Generate_Darks is
    Darks_Work_Directory : constant String := Image.Darks_Work_Directory;
    Darks_Fit_Filename   : constant String := Darks_Filename (The_Darks_Parameters);
    Result               : Dark_Result;
  begin
    User.Show ("Generate " & Darks_Fit_Filename);
    Session.Open (User.Show_Progress'unrestricted_access);
    Session.Change_Directory (Image.Collector_Directory);
    Session.Convert_Dark (Destination => Darks_Work_Directory);
    Session.Change_Directory (Darks_Work_Directory);
    Result := Check_Dark_Level (Session.Maximum_Mean_Brightness (Sequence_Name => "dark",
                                                                Work_Area     => Darks_Work_Directory,
                                                                Count         => Positive(The_Darks_Count)));
    if Result.Status = Dark_Accepted and then Action_Handler.Dark_Check_Active then
      Session.Stack_Dark (Darks_Fit_Filename);
      Log.Write ("Generated " & Darks_Fit_Filename);
    end if;
    Session.Close;
    Action_Handler.Set_Dark_Complete (Result);
  end Generate_Darks;


  procedure Generate_Flats is
    Flats_Work_Directory : constant String := Image.Flats_Work_Directory;
    Flats_Fit_Filename   : constant String := Image.Flats_Filename (The_Flats_Filename.S);
  begin
    Show ("Generate " & Flats_Fit_Filename);
    Session.Open (User.Show_Progress'unrestricted_access);
    Session.Change_Directory (Image.Collector_Directory);
    Session.Convert_Flat (Destination => Flats_Work_Directory);
    Session.Change_Directory (Flats_Work_Directory);
    Session.Stack_Flat (Flats_Fit_Filename);
    Session.Close;
    Action_Handler.Set_Complete;
    Log.Write ("Generated " & Flats_Fit_Filename);
  end Generate_Flats;


  Picture_Name  : constant String := Image.Picture_Name;
  Fits_Filename : constant String := Image.Fits_Filename;


  function Plate_Solution (Filename : String) return Fits.Plate_Information is
  begin
    if Fits.Read_Header (Filename) then
      declare
        Solution : constant Fits.Plate_Information := Fits.Plate_Solution;
      begin
        if Solution.Available then
          Log.Write ("FITS plate solution: " & Space.Image_Of (Space.Direction_Of (Ra  => Solution.Ra,
                                                                                   Dec => Solution.Dec)));
          Log.Write ("FITS rotation:" & Solution.Rotation'image);
        else
          Log.Warning ("FITS plate solution not available");
        end if;
        return Solution;
      end;
    end if;
    Log.Warning ("Cannot read FITS header");
    return (others => <>);
  end Plate_Solution;


  procedure Process_Lights (First            : Image.Number;
                            Last             : Image.Number;
                            Registered_Count : in out Image.Count) is

    use type Image.Count;

    Flats_Stacked_Fit : constant String := Image.Flats_Filename (The_Light_Parameters.Flats_Id.S);
    Darks_Stacked_Fit : constant String := Darks_Filename (The_Light_Parameters.Acquisition);

    Information  : Fits.Plate_Information;
    Light_Solved : Boolean := False;

    procedure Solve is
    begin
      Session.Plate_Solve (The_Light_Parameters.Target,
                           The_Light_Parameters.Focal_Length,
                           The_Light_Parameters.Pixel_Size,
                           Preserve_Orientation => True);
    end Solve;


    procedure Process_Light (Index : Image.Number) is
    begin
      Image.Prepare_Light (Index);
      Session.Change_Directory (Image.Raw_Directory);
      Session.Convert_Light (Destination => Image.Registration_Directory);
      Session.Change_Directory (Image.Registration_Directory);
      Session.Calibrate_Light (Dark         => Darks_Stacked_Fit,
                               Flat         => Flats_Stacked_Fit,
                               Single_Image => True);

      -- Solve the unregistered light, not the stack (which has the fixed reference position).
      Information := (others => <>);
      Light_Solved := False;
      begin
        Session.Load_First_Light;
        Solve;
        Light_Solved := True;
        if First /= 1 or else Last /= 1 then
          Session.Save_Fits (Image.Plate_Name);
          Log.Write ("Plate solution for light" & Index'image);
          Information := Plate_Solution (Image.Plate_Filename);
        end if;
      exception
      when Session.Not_Enough_Stars | Session.Plate_Solving_Failed =>
        Show ("Cannot plate solve light" & Index'image, Warning);
      end;

      if Registered_Count = 0 then
        -- Keep the original calibrated pixels of the first light as our fixed reference.
        Image.Preserve_Reference;
      else
        Session.Close_Image;
        Image.Prepare_Registration;
        begin
          Session.Register_Light;
        exception
        when Session.Not_Enough_Stars =>
          Show ("Cannot register light" & Index'image, Warning);
          return;
        end;
        Session.Close_Image;
        if not Image.Moved_Registered_Light (Registered_Count + 1) then
          Show ("Cannot register light" & Index'image, Warning);
          return;
        end if;
      end if;
      Registered_Count := @ + 1;
      Log.Write ("Registered light" & Index'image & " - count:" & Registered_Count'image);
    end Process_Light;


    procedure Clear_Incoming is
    begin
      if not Image.Cleared_Incoming then
        Log.Warning ("Incoming work area not cleared");
      end if;
    end Clear_Incoming;

  begin -- Process_Lights
    if not File.Exists (Darks_Stacked_Fit) then
      Show ("Darks " & Darks_Stacked_Fit & " not found", Warning);
      return;
    elsif not File.Exists (Flats_Stacked_Fit) then
      Show ("Flats " & Flats_Stacked_Fit & " not found", Warning);
      return;
    end if;

    Session.Open (User.Show_Progress'unrestricted_access);
    Session.Change_Directory (Work_Directory);

    for Index in First .. Last loop
      Process_Light (Index);
      if Index /= Last then
        -- Release the current image and sequence before reusing the work area.
        Session.Close_Image;
        Session.Change_Directory (Work_Directory);
      end if;
    end loop;

    if First = 1 and Last = 1 then
      -- The solved first light is already loaded, so no second plate solve is needed.
      if not Light_Solved then
        Session.Close;
        Clear_Incoming;
        return;
      end if;
    else
      Image.Reset_Stack_Sequence;
      Session.Change_Directory (Image.Stack_Directory);
      if Registered_Count = 1 then
        Session.Load (Image.Reference_Filename);
      else
        -- Let Siril discover the complete set of registered frames, including the new ones.
        User.Show ("Stack" & Registered_Count'image & " lights");
        Session.Stack_Light;
        Session.Load_Stacked_Light;
      end if;
      Solve;
    end if;

    Session.Remove_Background;
    Session.Calibrate_Color;

    Image.Delete_Fits;
    Session.Change_Directory (Work_Directory);
    Session.Save_Fits (Picture_Name);
    Session.Close;

    if First = 1 and Last = 1 then
      Log.Write ("Plate solution for light 1");
      Information := Plate_Solution (Fits_Filename);
    end if;
    User.Show ("Generated new picture");
    Renderer.New_Picture (Information);

    Clear_Incoming;
  exception
  when Session.Not_Enough_Stars | Session.Plate_Solving_Failed =>
    Session.Close;
    Clear_Incoming;
    raise;
  end Process_Lights;


  task body Control is
    The_Action       : Action;
    Collected_Count  : Image.Count := 0;
    Processed_Count  : Image.Count;
    Registered_Count : Image.Count := 0;
    use type Image.Number;
  begin
    accept Start;
    Log.Write ("started");
    loop
      begin
        Action_Handler.Get (The_Action);
        case The_Action is
        when Check_Dark =>
          Verify_First_Dark;
        when Process_Darks =>
          Generate_Darks;
        when Process_Flats =>
          Generate_Flats;
        when Start_Light_Sequence =>
          Collected_Count := 0;
          Registered_Count := 0;
        when Processing =>
          Processed_Count := Collected_Count + 1;
          Action_Handler.Get_Collected (Collected_Count);
          Image.Move (Processed_Count, Collected_Count);
          User.Show ("Process" & Processed_Count'image & " .." & Collected_Count'image);
          Process_Lights (Processed_Count, Collected_Count, Registered_Count);
        when Stop =>
          Processed_Count := 0;
          Collected_Count := 0;
          Registered_Count := 0;
          User.Show_Progress ("", SI.Percent'last);
          Show ("stopped");
          Action_Handler.Set_Stopped;
        when Shutdown =>
          exit;
        end case;
      exception
      when Session.Aborted =>
        null;
      when Session.Not_Enough_Stars =>
        Show ("Not enough stars detected!", Warning);
      when Session.Plate_Solving_Failed =>
        Show ("Plate solving failed!", Warning);
      end;
    end loop;
    Log.Write ("finalized");
  exception
  when Item: others =>
    Action_Handler.Set_Failed;
    Log.Termination (Item);
    User.Show_Error ("Error: Picture processing failed!");
  end Control;


  protected body Action_Handler is

    procedure Request_Dark_Check is
    begin
      if not Is_Failed and then not (The_Action in Shutdown | Stop) then
        The_Action := Check_Dark;
        Is_Waiting := False;
        Is_Complete := False;
        The_Dark_Result := (others => <>);
      end if;
    end Request_Dark_Check;


    function Dark_Check_Active return Boolean is (The_Action in Check_Dark | Process_Darks);


    procedure Evaluate_Darks is
    begin
      if not Is_Failed and then not (The_Action in Shutdown | Stop) then
        The_Action := Process_Darks;
        Is_Waiting := False;
        Is_Complete := False;
        The_Dark_Result := (others => <>);
      end if;
    end Evaluate_Darks;


    procedure Evaluate_Flats is
    begin
      if not Is_Failed and then not (The_Action in Shutdown | Stop) then
        The_Action := Process_Flats;
        Is_Waiting := False;
        Is_Complete := False;
      end if;
    end Evaluate_Flats;


    procedure New_Light_Sequence is
    begin
      if not Is_Failed and then not (The_Action in Shutdown | Stop) then
        The_Action := Start_Light_Sequence;
        The_Collected_Count := 0;
        The_Processed_Count := 0;
        Is_Waiting := False;
      end if;
    end New_Light_Sequence;


    procedure Set_Collected (The_Index : Image.Count) is
      use type Image.Count;
    begin
      if not Is_Failed and then not (The_Action in Shutdown | Stop) then
        The_Collected_Count := The_Index;
        The_Action := Processing;
        Is_Waiting := The_Collected_Count = 0 or else The_Collected_Count <= The_Processed_Count;
      end if;
    end Set_Collected;


    procedure Get_Collected (The_Index : out Image.Count) is
    begin
      The_Processed_Count := The_Collected_Count;
      The_Index := The_Collected_Count;
      if The_Action = Processing then
        Is_Waiting := True;
      end if;
    end Get_Collected;


    procedure Set_Stop is
    begin
      if not Is_Failed then
        The_Dark_Result := (others => <>);
        Is_Complete := True;
        Is_Waiting := False;
        The_Action := Stop;
      end if;
    end Set_Stop;


    procedure Set_Failed is
    begin
      Is_Failed := True;
    end Set_Failed;


    function Has_Failed return Boolean is (Is_Failed);


    procedure Set_Shutdown is
    begin
      Is_Waiting := False;
      The_Action := Shutdown;
    end Set_Shutdown;


    entry Get (Item : out Action) when not Is_Waiting is
    begin
      Item := The_Action;
      Is_Waiting := True;
    end Get;


    procedure Set_Complete is
    begin
      Is_Complete := True;
    end Set_Complete;


    entry Await_Completion when Is_Complete is
    begin
      Is_Complete := False;
    end Await_Completion;


    procedure Set_Dark_Complete (Result : Dark_Result) is
    begin
      if The_Action in Check_Dark | Process_Darks then
        The_Dark_Result := Result;
        Is_Complete := True;
      end if;
    end Set_Dark_Complete;


    entry Await_Dark_Completion (Result : out Dark_Result) when Is_Complete is
    begin
      Result := The_Dark_Result;
      Is_Complete := False;
    end Await_Dark_Completion;


    procedure Set_Stopped is
    begin
      The_Action := Processing;
      Is_Stopped := True;
    end Set_Stopped;


    entry Await_Stopped when Is_Stopped or Is_Failed is
    begin
      Is_Stopped := False;
    end Await_Stopped;

  end Action_Handler;

end Processor;
