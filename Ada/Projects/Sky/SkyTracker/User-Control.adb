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
    when Model_Point =>
      Enable_Action ("Model Point", Perform_Model_Point'access);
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


  procedure Define_Page (Group         : Gui.Group;
                         Show_Progress : Boolean := False) is

    Button_Group : constant Gui.Group := Gui.Create (Group, Gui.Horizontal);

    Target_Label : constant String := Lexicon.Image_Of (Lexicon.Target);

  begin
    Action_Button := Gui.Create (Button_Group, Handler => Handle_Action'access);
    Gui.Disable (Action_Button);
    Control_Button := Gui.Create (Button_Group, Handler => Handle_Control'access);
    Gui.Disable (Control_Button);
    if Show_Progress then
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
    Gui.Report_Progress (Progress_Bar, Natural(The_Progress));
  end Show;

end User.Control;
