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

with Ada.Unchecked_Conversion;
with Input;
with Lexicon;
with Sky.Catalog;

package body User.Control is

  package Handbox is

    procedure Create (Page_Group : Gui.Group);

    function Is_Enabled return Boolean;

    procedure Disable;

    procedure Enable;

    procedure Show_Speed (Item : String);

    procedure Show_Time_Offset (Item : String);

    procedure Hide_Time_Delta;

  end Handbox;


  procedure Disable_Handbox renames Handbox.Disable;

  procedure Enable_Handbox renames Handbox.Enable;


  Last_Speed : Angle.Value := Angle.Zero;

  procedure Show (Moving_Speed : Angle.Value) is
    use type Angle.Value;
  begin
    if Handbox.Is_Enabled and then Moving_Speed /= Last_Speed then
      Last_Speed := Moving_Speed;
      Handbox.Show_Speed (Angle.Speed_Image_Of (Moving_Speed));
    end if;
  end Show;


  Last_Time_Offset : Units.Time_Offset := Units.Time_Offset'first;

  procedure Show (Time_Offset : Units.Time_Offset) is
    use type Units.Time_Offset;
  begin
    if Handbox.Is_Enabled and then Time_Offset /= Last_Time_Offset then
      Last_Time_Offset := Time_Offset;
      Handbox.Show_Time_Offset (Units.Image_Of (Time_Offset));
    end if;
  end Show;


  procedure Hide_Time_Offset is
  begin
    Handbox.Hide_Time_Delta;
    Last_Time_Offset := Units.Time_Offset'first;
  end Hide_Time_Offset;


  package M3 is

    procedure Create (Page_Group : Gui.Group);

    procedure Show_Position (Item : Units.M3_Position);

  end M3;


  procedure Show (Position : Units.M3_Position) renames M3.Show_Position;


  generic
    Title : String;
    type Position_Type is delta <>;
    Step : Long_Float;
    Page_Step : Long_Float;
    Initialize_To_Actual : Boolean;
    type Command_Position is private;
    type Goto_Handler is access procedure (Position : Command_Position);
    with function Command_Position_Of (Position : Position_Type) return Command_Position;
  package Position_Control is

    procedure Create (Page_Group : Gui.Group);

    procedure Install (Handler      : not null Goto_Handler;
                       Min_Position : Position_Type;
                       Max_Position : Position_Type) with Pre => Min_Position < Max_Position;

    procedure Hide;

    procedure Show;

    procedure Update (Exists   : Boolean;
                      Position : Position_Type;
                      Moving   : Boolean;
                      Enabled  : Boolean);

  end Position_Control;


  package body Position_Control is

    The_Group     : Gui.Group;
    The_Button    : Gui.Button;
    The_Requested : Gui.Value_Box;
    The_Actual    : Gui.Value_Box;
    The_Slider    : Gui.Track_Bar;

    The_Handler : Goto_Handler;
    The_Minimum : Position_Type := 0.0;
    The_Maximum : Position_Type := 0.0;
    Requested   : Position_Type := 0.0;
    Actual      : Position_Type := 0.0;

    Is_Available : Boolean := False;
    Is_Enabled   : Boolean := False;
    Is_Moving    : Boolean := False;


    procedure Show_Symbol is
    begin
      if not Is_Available then
        Gui.Set_Symbol (The_Button, Gui.Empty);
      elsif Is_Moving then
        Gui.Set_Symbol (The_Button, Gui.Arrow_Left_Right);
        Gui.Enable (The_Button);
      elsif Requested < Actual then
        Gui.Set_Symbol (The_Button, Gui.Goto_Left);
        Gui.Enable (The_Button);
      elsif Requested > Actual then
        Gui.Set_Symbol (The_Button, Gui.Goto_Right);
        Gui.Enable (The_Button);
      else
        Gui.Set_Symbol (The_Button, Gui.Stop_Symbol);
        Gui.Disable (The_Button);
      end if;
    end Show_Symbol;


    procedure Slider_Changed is
    begin
      if Is_Available then
        Requested := Position_Type(Long_Float(The_Minimum) + Long_Float(Gui.Get_Position (The_Slider)) * Step);
        Gui.Set_Text (The_Requested, Requested'image);
        Show_Symbol;
      end if;
    end Slider_Changed;


    procedure Go_To_Position is
    begin
      The_Handler (Command_Position_Of (Requested));
    end Go_To_Position;


    procedure Create (Page_Group : Gui.Group) is
      Value_Field_Size : constant := 50;
      Position_Group   : Gui.Group;
    begin
      The_Group := Gui.Create (Page_Group, Gui.Vertical, Title, Equal_Cells => False);
      Position_Group := Gui.Create (The_Group, Gui.Horizontal, Equal_Cells => False);
      The_Button := Gui.Create (Position_Group, Gui.Empty,
                                Handler     => Go_To_Position'unrestricted_access,
                                Button_Size => Button_Size);
      The_Requested := Gui.Create (Position_Group, Minimum_Width => Value_Field_Size);
      The_Actual := Gui.Create (Position_Group, Minimum_Width => Value_Field_Size);
      The_Slider := Gui.Create (The_Group, Slider_Changed'unrestricted_access);
      Gui.Disable (The_Group);
      Gui.Hide (The_Group);
    end Create;


    procedure Install (Handler      : not null Goto_Handler;
                       Min_Position : Position_Type;
                       Max_Position : Position_Type) is
    begin
      The_Handler := Handler;
      The_Minimum := Min_Position;
      The_Maximum := Max_Position;
      Gui.Define_Range (The_Slider, Positive((Long_Float(The_Maximum) - Long_Float(The_Minimum)) / Step));
      Gui.Define_Page_Step (The_Slider, Positive(Page_Step / Step));
    end Install;


    procedure Hide is
    begin
      if not Gui.Is_Hidden (The_Group) then
        Gui.Hide (The_Group);
      end if;
    end Hide;


    procedure Show is
    begin
      if Gui.Is_Hidden (The_Group) then
        Gui.Show (The_Group);
      end if;
    end Show;


    procedure Update (Exists   : Boolean;
                      Position : Position_Type;
                      Moving   : Boolean;
                      Enabled  : Boolean) is

      Enable_Group : constant Boolean := Exists and Enabled;

    begin
      if Exists then
        if not Is_Available or else Position /= Actual then
          Actual := Position;
          Gui.Set_Text (The_Actual, Actual'image);
        end if;
        if not Is_Available then
          if Initialize_To_Actual then
            Requested := Actual;
          else
            Requested := 0.0;
          end if;
          Requested := Position_Type'max (The_Minimum, Position_Type'min (Requested, The_Maximum));
          Gui.Set_Position (The_Slider, Natural((Long_Float(Requested) - Long_Float(The_Minimum)) / Step));
          Gui.Set_Text (The_Requested, Requested'image);
        end if;
      elsif Is_Available then
        Actual := 0.0;
        Gui.Set_Text (The_Actual, "");
        Gui.Set_Text (The_Requested, "");
      end if;
      Is_Available := Exists;
      Is_Moving := Moving;
      Show_Symbol;
      if Enable_Group /= Is_Enabled then
        Is_Enabled := Enable_Group;
        if Is_Enabled then
          Gui.Enable (The_Group);
        else
          Gui.Disable (The_Group);
        end if;
      end if;
    end Update;

  end Position_Control;


  function Command_Position_Of (Position : PWI4.Microns) return PWI4.Microns is
  begin
    return Position;
  end Command_Position_Of;

  package Focuser is new Position_Control (Title                => "Focuser",
                                           Position_Type        => PWI4.Microns,
                                           Step                 => PWI4.Microns_Delta,
                                           Page_Step            => 50.0,
                                           Initialize_To_Actual => True,
                                           Command_Position     => PWI4.Microns,
                                           Goto_Handler         => Focuser_Goto_Handler,
                                           Command_Position_Of  => Command_Position_Of);

  procedure Define (Handler      : not null Focuser_Goto_Handler;
                    Min_Position : PWI4.Microns;
                    Max_Position : PWI4.Microns) renames Focuser.Install;

  procedure Show (Exists   : Boolean;
                  Position : PWI4.Microns;
                  Moving   : Boolean;
                  Enabled  : Boolean) renames Focuser.Update;


  function Command_Position_Of (Position : Degrees) return PWI4.Degrees is
  begin
    return PWI4.Degrees(Position);
  end Command_Position_Of;

  package Rotator is new Position_Control (Title                => "Rotator",
                                           Position_Type        => Degrees,
                                           Step                 => Degrees_Delta,
                                           Page_Step            => 10.0,
                                           Initialize_To_Actual => False,
                                           Command_Position     => PWI4.Degrees,
                                           Goto_Handler         => Rotator_Goto_Handler,
                                           Command_Position_Of  => Command_Position_Of);

  procedure Define (Handler   : not null Rotator_Goto_Handler;
                    Min_Angle : Degrees;
                    Max_Angle : Degrees) renames Rotator.Install;

  procedure Show (Exists   : Boolean;
                  Position : Degrees;
                  Slewing  : Boolean;
                  Enabled  : Boolean) renames Rotator.Update;


  package body Handbox is

    procedure Center is
    begin
      Input.Put (Input.Go_Back, Input.Gui);
    end Center;


    procedure Move_Up (Event : Gui.Button_Event) is
    begin
      case Event is
      when Gui.Pressed =>
        Input.Put (Input.Move_Up, Input.Gui);
      when Gui.Released =>
        Input.Put (Input.End_Command, Input.Gui);
      end case;
    end Move_Up;


    procedure Move_Down (Event : Gui.Button_Event) is
    begin
      case Event is
      when Gui.Pressed =>
        Input.Put (Input.Move_Down, Input.Gui);
      when Gui.Released =>
        Input.Put (Input.End_Command, Input.Gui);
      end case;
    end Move_Down;


    procedure Move_Left (Event : Gui.Button_Event) is
    begin
      case Event is
      when Gui.Pressed =>
        Input.Put (Input.Move_Left, Input.Gui);
      when Gui.Released =>
        Input.Put (Input.End_Command, Input.Gui);
      end case;
    end Move_Left;


    procedure Move_Right (Event : Gui.Button_Event) is
    begin
      case Event is
      when Gui.Pressed =>
        Input.Put (Input.Move_Right, Input.Gui);
      when Gui.Released =>
        Input.Put (Input.End_Command, Input.Gui);
      end case;
    end Move_Right;


    Speed_Value : Gui.Value_Box;

    procedure Show_Speed (Item : String) is
    begin
      Gui.Set_Text (Speed_Value, Item);
    end Show_Speed;


    procedure Decrease_Speed is
    begin
      Input.Put (Input.Previous_Speed, Input.Gui);
    end Decrease_Speed;


    procedure Increase_Speed is
    begin
      Input.Put (Input.Next_Speed, Input.Gui);
    end Increase_Speed;


    Time_Delta       : Gui.Group;
    Time_Delta_Value : Gui.Value_Box;

    procedure Show_Time_Offset (Item : String) is
    begin
      Gui.Set_Text (Time_Delta_Value, Item);
      Gui.Show (Time_Delta);
    end Show_Time_Offset;


    procedure Hide_Time_Delta is
    begin
      Gui.Hide (Time_Delta);
    end Hide_Time_Delta;


    procedure Decrease_Time (Event : Gui.Button_Event) is
    begin
      case Event is
      when Gui.Pressed =>
        Input.Put (Input.Start_Time_Decrease, Input.Gui);
      when Gui.Released =>
        Input.Put (Input.End_Time_Change, Input.Gui);
      end case;
    end Decrease_Time;


    procedure Increase_Time (Event : Gui.Button_Event) is
    begin
      case Event is
      when Gui.Pressed =>
        Input.Put (Input.Start_Time_Increase, Input.Gui);
      when Gui.Released =>
        Input.Put (Input.End_Time_Change, Input.Gui);
      end case;
    end Increase_Time;


    The_Group : Gui.Group;

    function Is_Enabled return Boolean is (Gui.Is_Enabled (The_Group));


    procedure Disable is
    begin
      Gui.Disable (The_Group);
    end Disable;


    procedure Enable is
    begin
      Gui.Enable (The_Group);
    end Enable;


    procedure Create (Page_Group : Gui.Group) is

      Directions : Gui.Group;
      Top        : Gui.Group;
      Middle     : Gui.Group;
      Bottom     : Gui.Group;
      Speed      : Gui.Group;

    begin
      The_Group := Gui.Create (Page_Group, Gui.Vertical, "Handbox", Equal_Cells => False);

      Directions := Gui.Create (The_Group, Gui.Vertical);

      Top := Gui.Create (Directions, Gui.Horizontal, Equal_Cells => False);
      Gui.Space (Top);
      Gui.Create (Top, Gui.Arrow_Up,
                  Handler     => Move_Up'unrestricted_access,
                  Button_Size => Button_Size);
      Gui.Space (Top);

      Middle := Gui.Create (Directions, Gui.Horizontal, Equal_Cells => False);
      Gui.Space (Middle);
      Gui.Create (Middle, Gui.Arrow_Left,
                  Handler     => Move_Left'unrestricted_access,
                  Button_Size => Button_Size);
      Gui.Create (Middle, Gui.Cross_Symbol,
                  Handler     => Center'unrestricted_access,
                  Button_Size => Button_Size);
      Gui.Create (Middle, Gui.Arrow_Right,
                  Handler     => Move_Right'unrestricted_access,
                  Button_Size => Button_Size);
      Gui.Space (Middle);

      Bottom := Gui.Create (Directions, Gui.Horizontal, Equal_Cells => False);
      Gui.Space (Bottom);
      Gui.Create (Bottom, Gui.Arrow_Down,
                  Handler     => Move_Down'unrestricted_access,
                  Button_Size => Button_Size);
      Gui.Space (Bottom);

      Speed := Gui.Create (The_Group, Gui.Horizontal, "Speed", Equal_Cells => False);
      Gui.Create (Speed, Gui.Goto_Left,
                  Handler     => Decrease_Speed'unrestricted_access,
                  Button_Size => Button_Size);
      Speed_Value := Gui.Create (Speed);
      Gui.Create (Speed, Gui.Goto_Right,
                  Handler     => Increase_Speed'unrestricted_access,
                  Button_Size => Button_Size);

      Time_Delta := Gui.Create (The_Group, Gui.Horizontal, "Time Δ", Equal_Cells => False);
      Gui.Create (Time_Delta, Gui.Goto_Left,
                  Handler     => Decrease_Time'unrestricted_access,
                  Button_Size => Button_Size);
      Time_Delta_Value := Gui.Create (Time_Delta);
      Gui.Create (Time_Delta, Gui.Goto_Right,
                  Handler     => Increase_Time'unrestricted_access,
                  Button_Size => Button_Size);
      Gui.Hide (Time_Delta);

      Gui.Disable (The_Group);
    end Create;

  end Handbox;


  package body M3 is

    The_Group  : Gui.Group;
    The_Button : Gui.Button;
    The_Value  : Gui.Value_Box;

    Last_Position : Units.M3_Position := Units.Unknown;

    procedure Show_Position (Item : Units.M3_Position) is
      use all type Units.M3_Position;
    begin
      if Last_Position /= Item then
        Last_Position := Item;
        case Item is
        when Camera =>
          Gui.Set_Text (The_Value, Lexicon.Image_Of (Lexicon.Camera));
          Gui.Set_Symbol (The_Button, Gui.Goto_Left);
          Gui.Enable (The_Group);
          Focuser.Show;
          Rotator.Show;
        when Ocular =>
          Gui.Set_Text (The_Value, Lexicon.Image_Of (Lexicon.Ocular));
          Gui.Set_Symbol (The_Button, Gui.Goto_Right);
          Gui.Enable (The_Group);
          Focuser.Hide;
          Rotator.Hide;
        when Between =>
          Gui.Set_Text (The_Value, "");
          Gui.Set_Symbol (The_Button, Gui.Arrow_Left_Right);
          Gui.Disable (The_Group);
        when Unknown =>
          Gui.Set_Text (The_Value, "");
          Gui.Set_Symbol (The_Button, Gui.Empty);
          Gui.Disable (The_Group);
        end case;
      end if;
    end Show_Position;


    procedure Rotate is
    begin
      Input.Put (Input.Rotate, Input.Gui);
    end Rotate;


    procedure Create (Page_Group : Gui.Group) is

    begin
      The_Group := Gui.Create (Page_Group, Gui.Horizontal, "M3", Equal_Cells => False);
      The_Button := Gui.Create (The_Group, Gui.Empty,
                                Handler     => Rotate'unrestricted_access,
                                Button_Size => Button_Size);
      The_Value := Gui.Create (The_Group);
      Gui.Disable (The_Group);
    end Create;

  end M3;


  Action_Button  : Gui.Button;
  Control_Button : Gui.Button;
  Progress_Bar   : Gui.Progress_Bar;
  Target         : Gui.Value_Box;
  Description    : Gui.Value_Box;
  Target_List    : Gui.List_View;

  Perform_Action  : Procedure_Access := No_Operation'access;
  Perform_Control : Procedure_Access := No_Operation'access;

  The_Targets : Name.Id_List_Access;

  The_Targets_Column : Gui.Column;

  Target_Is_Defined : Boolean := False;

  function Target_Defined return Boolean is (Target_Is_Defined);


  function Target_Image return String is
  begin
    return Gui.Contents_Of (Target);
  end Target_Image;


  procedure Set_Target (Image : String) is
  begin
    if Image = "" then
      Target_Is_Defined := False;
    else
      Log.Write ("Target: " & Image);
      Target_Is_Defined := True;
    end if;
    Gui.Set_Text (Target, Image);
    Gui.Set_Text (Description, "");
  end Set_Target;


  procedure Set_Description (Image : String) is
  begin
    Gui.Set_Text (Description, Image);
  end Set_Description;


  procedure Clear_All_Targets is
  begin
    Gui.Hide (Target_List);
    Gui.Remove_All_From (Target_List);
  end Clear_All_Targets;


  procedure Define_New (Targets : Name.Id_List_Access) is
  begin
    The_Targets := Targets;
    Gui.Set_Title (The_Targets_Column, Sky.Catalog.Image_Of (The_Targets.Kind));
    Update_Targets;
    Gui.Show (Target_List);
  end Define_New;


  procedure Update_Target_List is

    procedure Remove_Target (Index : Natural) is
    begin
      Gui.Remove_From (Target_List, Index);
    end Remove_Target;

    procedure Insert_Target (Item  : Name.Id_Access;
                             Index : Natural) is
      function Convert is new Ada.Unchecked_Conversion (Name.Id_Access, Gui.Information);
    begin
      Gui.Add_To (Target_List, Index, Convert(Item));
    end Insert_Target;

  begin -- Update_Targets
    Name.Update (The_Targets, Remove_Target'access, Insert_Target'access);
  end Update_Target_List;


  procedure Handle_Action is
  begin
    Perform_Action.all;
  end Handle_Action;


  procedure Handle_Control is
  begin
    Perform_Control.all;
  end Handle_Control;


  procedure Define_Buttons (Left  : Left_Button;
                            Right : Right_Button) is

    procedure Disable_Action is
    begin
      Disable (Action_Button);
      Perform_Action := No_Operation'access;
    end Disable_Action;

    procedure Enable_Action (The_Text   : String;
                             The_Action : Procedure_Access) is
    begin
      Enable (Action_Button, The_Text);
      Perform_Action := The_Action;
    end Enable_Action;

    procedure Enable_Control (The_Text    : String;
                              The_Control : Procedure_Access) is
    begin
      Enable (Control_Button, The_Text);
      Perform_Control := The_Control;
    end Enable_Control;

  begin -- Define_Buttons
    case Left is
    when Disable =>
      Disable_Action;
    when Go_To =>
      if Target_Is_Defined then
        Enable_Action ("Goto", Perform_Goto'access);
      else
        Disable_Action;
      end if;
    when Auto_Focus =>
      Enable_Action ("Auto Focus", Perform_Auto_Focus'access);
    when View =>
      Enable_Action ("View", Perform_View'access);
    when Startup =>
      Enable_Action ("Startup", Perform_Startup'access);
    end case;
    case Right is
    when Disable =>
      Disable (Control_Button);
      Perform_Control := No_Operation'access;
    when Park =>
      Enable_Control ("Park", Perform_Park'access);
    when Stop =>
      Enable_Control ("Stop", Perform_Stop'access);
    when End_Taking =>
      Enable_Control ("End", Perform_End_Taking'access);
    when Unpark =>
      Enable_Control ("Unpark", Perform_Unpark'access);
    when Shutdown =>
      Enable_Control ("Shutdown", Perform_Shutdown'access);
    end case;
  end Define_Buttons;


  function Convertion is new Ada.Unchecked_Conversion (Gui.Information, Name.Id_Access);

  function Display_Text_Handler (For_Column       : Natural;
                                 With_Information : Gui.Information) return String is
    Name_Id : constant Name.Id_Access := Convertion (With_Information);
    use type Name.Id_Access;
  begin
    if For_Column = 0 then
      if Name_Id = null then
        return "";
      else
        return Name.Image_Of (Name_Id.all);
      end if;
    else
      raise Program_Error;
    end if;
  exception
  when others =>
    Log.Error ("Display_Text_Handler failed");
    return "";
  end Display_Text_Handler;


  procedure Select_Target (Item : Gui.Information) is
    Name_Id : constant Name.Id_Access := Convertion (Item);
    use type Name.Id_Access;
  begin
    if Name_Id /= null then
      Set_Target (Name.Image_Of (Name_Id.all));
    end if;
    Perform_Define_Target;
  exception
  when others =>
    Log.Error ("Select_Target failed");
  end Select_Target;


  Is_Cdk : Boolean := False;

  procedure Define (Group : Gui.Group;
                    Kind  : Units.Telescope_Kind) is

    Target_Label : constant String := Lexicon.Image_Of (Lexicon.Target);
    Button_Group : Gui.Group;

    use all type Units.Telescope_Kind;

  begin
    Is_Cdk := Kind = Cdk;
    Handbox.Create (Group);
    if Is_Cdk then
      M3.Create (Group);
      Focuser.Create (Group);
      Rotator.Create (Group);
    end if;
    Button_Group := Gui.Create (Group, Gui.Horizontal);
    Action_Button := Gui.Create (Button_Group, Handler => Handle_Action'access);
    Gui.Disable (Action_Button);
    Control_Button := Gui.Create (Button_Group, Handler => Handle_Control'access);
    Gui.Disable (Control_Button);
    if Is_Cdk then
      Progress_Bar := Gui.Create (Group);
    end if;
    Target := Gui.Create (Group, Name => Target_Label);
    Description := Gui.Create (Group, Expand => False);
    Target_List := Gui.Create (Parent            => Group,
                               Get_Text          => Display_Text_Handler'access,
                               Click_Handler     => Select_Target'access,
                               Click             => Gui.Single_Click,
                               Proportional_Font => True);

    The_Targets_Column := Gui.Add_Column (Target_List);
  end Define;


  procedure Show (The_Progress : Progress.Percent) is
  begin
    if Is_Cdk then
      Gui.Report_Progress (Progress_Bar, Natural(The_Progress));
    end if;
  end Show;

end User.Control;
