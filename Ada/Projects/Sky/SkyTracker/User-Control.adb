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
with Stellarium;

package body User.Control is

  Button_Size : constant := 30;


  package Handbox is

    procedure Create (Page_Group : Gui.Group);

    function Is_Enabled return Boolean;

    procedure Disable;

    procedure Enable;

    procedure Show_Speed (Item : String);

  end Handbox;


  procedure Disable_Handbox renames Handbox.Disable;

  procedure Enable_Handbox renames Handbox.Enable;


  Last_Speed  : Angle.Value := Angle.Zero;

  procedure Show (Moving_Speed : Angle.Value) is
    use type Angle.Value;
  begin
    if Handbox.Is_Enabled and then Moving_Speed /= Last_Speed then
      Handbox.Show_Speed (Angle.Speed_Image_Of (Moving_Speed));
      Last_Speed := Moving_Speed;
    end if;
  end Show;


  package M3 is

    procedure Create (Page_Group : Gui.Group);

    procedure Show_Position (Item : Units.M3_Position);

  end M3;


  procedure Show (Position : Units.M3_Position) renames M3.Show_Position;


  package Focuser is

    procedure Create (Page_Group : Gui.Group);

    procedure Install (Handler      : Focuser_Goto_Handler;
                       Min_Position : PWI4.Microns;
                       Max_Position : PWI4.Microns);

    procedure Update (Exists   : Boolean;
                      Position : PWI4.Microns;
                      Moving   : Boolean);

  end Focuser;


  procedure Define (Handler      : Focuser_Goto_Handler;
                    Min_Position : PWI4.Microns;
                    Max_Position : PWI4.Microns) renames Focuser.Install;

  procedure Show (Exists   : Boolean;
                  Position : PWI4.Microns;
                  Moving   : Boolean) renames Focuser.Update;


  package body Handbox is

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

      Speed_Size  : constant := 90;

      Speed      : Gui.Group;
      Directions : Gui.Group;
      Top        : Gui.Group;
      Middle     : Gui.Group;
      Bottom     : Gui.Group;
      Dummy      : Gui.Button;

    begin
      The_Group := Gui.Create (Page_Group, Gui.Vertical, "Handbox", Equal_Cells => False);

      Directions := Gui.Create (The_Group, Gui.Vertical);

      Top := Gui.Create (Directions, Gui.Horizontal, Equal_Cells => False);
      Gui.Space (Top);
      Dummy := Gui.Create (Top, Gui.Arrow_Up,
                           Handler     => Move_Up'unrestricted_access,
                           Button_Size => Button_Size);
      Gui.Space (Top);

      Middle := Gui.Create (Directions, Gui.Horizontal, Equal_Cells => False);
      Gui.Space (Middle);
      Dummy := Gui.Create (Middle, Gui.Arrow_Left,
                           Handler     => Move_Left'unrestricted_access,
                           Button_Size => Button_Size);
      Dummy := Gui.Create (Middle, Gui.Cross_Symbol,
                           Handler     => Center'unrestricted_access,
                           Button_Size => Button_Size);
      Dummy := Gui.Create (Middle, Gui.Arrow_Right,
                           Handler     => Move_Right'unrestricted_access,
                           Button_Size => Button_Size);
      Gui.Space (Middle);

      Bottom := Gui.Create (Directions, Gui.Horizontal, Equal_Cells => False);
      Gui.Space (Bottom);
      Dummy := Gui.Create (Bottom, Gui.Arrow_Down,
                           Handler     => Move_Down'unrestricted_access,
                           Button_Size => Button_Size);
      Gui.Space (Bottom);

      Speed := Gui.Create (The_Group, Gui.Horizontal, "Speed", Equal_Cells => False);
      Dummy := Gui.Create (Speed, Gui.Goto_Left,
                           Handler     => Decrease_Speed'unrestricted_access,
                           Button_Size => Button_Size);
      Speed_Value := Gui.Create_Value (Speed, Minimum_Width => Speed_Size);
      Dummy := Gui.Create (Speed, Gui.Goto_Right,
                           Handler     => Increase_Speed'unrestricted_access,
                           Button_Size => Button_Size);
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
        when Ocular =>
          Gui.Set_Text (The_Value, Lexicon.Image_Of (Lexicon.Ocular));
          Gui.Set_Symbol (The_Button, Gui.Goto_Right);
          Gui.Enable (The_Group);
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
      The_Value := Gui.Create_Value (The_Group);
      Gui.Disable (The_Group);
    end Create;

  end M3;


  package body Focuser is

    The_Group     : Gui.Group;
    The_Button    : Gui.Button;
    The_Requested : Gui.Value_Box;
    The_Actual    : Gui.Value_Box;
    The_Slider    : Gui.Track_Bar;

    The_Handler : Focuser_Goto_Handler;
    The_Minimum : Natural := 0;
    The_Maximum : Natural := 0;
    Requested   : Natural := 0;
    Actual      : Natural := 0;

    Is_Created   : Boolean := False;
    Is_Installed : Boolean := False;
    Is_Available : Boolean := False;
    Is_Moving    : Boolean := False;

    procedure Show_Symbol is
    begin
      if not Is_Available then
        Gui.Set_Symbol (The_Button, Gui.Empty);
        Gui.Disable (The_Group);
      elsif Is_Moving then
        Gui.Set_Symbol (The_Button, Gui.Arrow_Left_Right);
        Gui.Disable (The_Group);
      else
        Gui.Enable (The_Group);
        if Requested < Actual then
          Gui.Set_Symbol (The_Button, Gui.Goto_Left);
          Gui.Enable (The_Button);
        elsif Requested > Actual then
          Gui.Set_Symbol (The_Button, Gui.Goto_Right);
          Gui.Enable (The_Button);
        else
          Gui.Set_Symbol (The_Button, Gui.Stop_Symbol);
          Gui.Disable (The_Button);
        end if;
      end if;
    end Show_Symbol;


    procedure Slider_Changed is
    begin
      if Is_Available and not Is_Moving then
        Requested := The_Minimum + Gui.Get_Position (The_Slider);
        Gui.Set_Text (The_Requested, Natural'image (Requested));
        Show_Symbol;
      end if;
    end Slider_Changed;


    procedure Go_To_Position is
    begin
      if Is_Available and not Is_Moving and Requested /= Actual then
        The_Handler (PWI4.Microns (Requested));
      end if;
    end Go_To_Position;


    procedure Create (Page_Group : Gui.Group) is
      Value_Field_Size : constant := 50;
      Position_Group   : Gui.Group;
    begin
      The_Group := Gui.Create (Page_Group, Gui.Vertical, "Focuser", Equal_Cells => False);
      Position_Group := Gui.Create (The_Group, Gui.Horizontal, Equal_Cells => False);
      The_Button := Gui.Create (Position_Group, Gui.Empty,
                                Handler     => Go_To_Position'unrestricted_access,
                                Button_Size => Button_Size);
      The_Requested := Gui.Create_Value (Position_Group, Minimum_Width => Value_Field_Size);
      The_Actual := Gui.Create_Value (Position_Group, Minimum_Width => Value_Field_Size);
      The_Slider := Gui.Create (The_Group, Slider_Changed'unrestricted_access);
      Gui.Disable (The_Group);
      Is_Created := True;
    end Create;


    procedure Install (Handler      : Focuser_Goto_Handler;
                       Min_Position : PWI4.Microns;
                       Max_Position : PWI4.Microns) is
      Minimum : constant Natural := Natural (Min_Position);
      Maximum : constant Natural := Natural (Max_Position);
    begin
      if not Is_Created then
        return;
      end if;
      if Handler = null or else Minimum >= Maximum then
        raise Program_Error;
      end if;
      The_Handler := Handler;
      if not Is_Installed or else Minimum /= The_Minimum or else Maximum /= The_Maximum then
        The_Minimum := Minimum;
        The_Maximum := Maximum;
        Gui.Define_Range (The_Slider, Maximum - Minimum);
        Is_Installed := True;
        Is_Available := False;
      end if;
    end Install;


    procedure Update (Exists   : Boolean;
                      Position : PWI4.Microns;
                      Moving   : Boolean) is
    begin
      if not Is_Created or else not Is_Installed then
        return;
      end if;
      if Exists then
        Actual := Natural (Position);
        Gui.Set_Text (The_Actual, Natural'image (Actual));
        if not Is_Available then
          Requested := Natural'max (The_Minimum, Natural'min (Actual, The_Maximum));
          Gui.Set_Position (The_Slider, Requested - The_Minimum);
          Gui.Set_Text (The_Requested, Natural'image (Requested));
        end if;
      else
        Gui.Set_Text (The_Actual, "");
        Gui.Set_Text (The_Requested, "");
      end if;
      Is_Available := Exists;
      Is_Moving := Moving;
      Show_Symbol;
    end Update;

  end Focuser;


  Action_Button  : Gui.Button;
  Control_Button : Gui.Button;
  Progress_Bar   : Gui.Progress_Bar;
  Target         : Gui.Plain_Edit_Box;
  Description    : Gui.Plain_Edit_Box;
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


  Is_Cdk_700 : Boolean := False;

  procedure Define_Page (Group : Gui.Group) is

    Target_Label : constant String := Lexicon.Image_Of (Lexicon.Target);
    Button_Group : Gui.Group;

    use all type Units.Telescope_Model;

  begin
    Is_Cdk_700 := Stellarium.Telescope_Model = CDK_700;
    Handbox.Create (Group);
    if Is_Cdk_700 then
      M3.Create (Group);
      Focuser.Create (Group);
    end if;
    Button_Group := Gui.Create (Group, Gui.Horizontal);
    Action_Button := Gui.Create (Button_Group, Handler => Handle_Action'access);
    Gui.Disable (Action_Button);
    Control_Button := Gui.Create (Button_Group, Handler => Handle_Control'access);
    Gui.Disable (Control_Button);
    if Is_Cdk_700 then
      Progress_Bar := Gui.Create (Group);
    end if;
    Target := Gui.Create (Group, Target_Label);
    Description := Gui.Create (Group);
    Target_List := Gui.Create (Parent            => Group,
                               Get_Text          => Display_Text_Handler'access,
                               Click_Handler     => Select_Target'access,
                               Click             => Gui.Single_Click,
                               Proportional_Font => True);

    The_Targets_Column := Gui.Add_Column (Target_List);
  end Define_Page;


  procedure Show (The_Progress : Progress.Percent) is
  begin
    if Is_Cdk_700 then
      Gui.Report_Progress (Progress_Bar, Natural(The_Progress));
    end if;
  end Show;

end User.Control;
