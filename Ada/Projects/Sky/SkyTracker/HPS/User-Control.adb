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
with Lexicon;
with Sky.Catalog;

package body User.Control is

  Action_Button  : Gui.Button;
  Control_Button : Gui.Button;
  Target         : Gui.Plain_Edit_Box;
  Description    : Gui.Plain_Edit_Box;
  Target_List    : Gui.List_View;

  Perform_Action  : Procedure_Access := No_Operation'access;
  Perform_Control : Procedure_Access := No_Operation'access;

  The_Targets : Name.Id_List_Access;

  The_Targets_Column : Gui.Column;


  function Target_Image return String is
  begin
    return Gui.Contents_Of (Target);
  end Target_Image;


  procedure Set_Target (Image : String) is
  begin
    if Image = "" then
      The_Target_Selection := No_Target;
    else
      Log.Write ("Target: " & Image);
      The_Target_Selection := Target_Object;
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


  procedure Perform_View is
  begin
    Signal_Action (View);
  end Perform_View;


  procedure Define_Buttons is

    procedure Disable_Action is
    begin
      Disable (Action_Button);
      Perform_Action := No_Operation'access;
    end Disable_Action;

    procedure Disable_Control is
    begin
      Disable (Control_Button);
      Perform_Control := No_Operation'access;
    end Disable_Control;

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

    procedure Enable_View is
    begin
      if The_Target_Selection = No_Target then
        Disable_Action;
      else
        Enable_Action ("View", Perform_View'access);
      end if;
    end Enable_View;

    procedure Enable_Goto is
    begin
      if The_Target_Selection = No_Target then
        Disable_Action;
      else
        Enable_Action ("Goto", Perform_Goto'access);
      end if;
    end Enable_Goto;

    procedure Enable_Park is
    begin
      Enable_Control ("Park", Perform_Park'access);
    end Enable_Park;

    procedure Enable_Stop is
    begin
      Enable_Control ("Stop", Perform_Stop'access);
    end Enable_Stop;

  begin -- Define_Buttons
    case The_Status is
    when Disconnected | Error_State | Inhibited | Unparking =>
      Disable_Action;
      Disable_Control;
    when Parked =>
      Disable_Action;
      Enable_Control ("Unpark", Perform_Unpark'access);
    when Slewing | Parking | Homing | Following | Transit_State | Positioned =>
      Enable_Goto;
      Enable_Stop;
    when Stopped | Outside =>
      Enable_Goto;
      Enable_Park;
    when Tracking =>
      if Target_Is_Sun then
        Enable_Goto;
        Disable_Control;
      else
        case The_Mode is
        when Normal =>
          if Processing_Is_Enabled then
            Enable_View;
          else
            Enable_Goto;
          end if;
        when Acquiring | Taking_Darks | Taking_Flats =>
          Disable_Action;
        when Building_Pointing_Model =>
          Enable_Goto;
        end case;
        Enable_Stop;
      end if;
    when Capturing | Focusing | Solving =>
      Disable_Action;
      Enable_Stop;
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
    Signal_Action (Define_Target);
  exception
  when others =>
    Log.Error ("Select_Target failed");
  end Select_Target;


  procedure Define_Page (Group : Gui.Group) is

    Button_Group  : constant Gui.Group := Gui.Create (Group, Gui.Horizontal);

    Target_Label : constant String := Lexicon.Image_Of (Lexicon.Target);

  begin
    Action_Button := Gui.Create (Button_Group, Handler => Handle_Action'access);
    Gui.Disable (Action_Button);
    Control_Button := Gui.Create (Button_Group, Handler => Handle_Control'access);
    Gui.Disable (Control_Button);

    Target := Gui.Create (Group, Target_Label);
    Description := Gui.Create (Group);

    Target_List := Gui.Create (Parent            => Group,
                               Get_Text          => Display_Text_Handler'access,
                               Click_Handler     => Select_Target'access,
                               Click             => Gui.Single_Click,
                               Proportional_Font => True);

    The_Targets_Column := Gui.Add_Column (Target_List);
  end Define_Page;

end User.Control;
