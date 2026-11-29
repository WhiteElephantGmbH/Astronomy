-- *********************************************************************************************************************
-- *                       (c) 2002 .. 2026 by White Elephant GmbH, Schaffhausen, Switzerland                          *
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

with Ada.Streams;
with Win32.Windef;
with Win32.Wingdi; pragma Elaborate (Win32.Wingdi);
with Win32.Winuser;

package Gui_2 is

  ----------------
  -- Exceptions --
  ----------------

  Action_Routine_Is_Defined    : exception;
  Main_Window_Creation_Failure : exception;
  Sequence_Error               : exception;
  Status_Line_Creation_Failure : exception;
  Tab_Creation_Failure         : exception;


  ------------------------
  -- Common definitions --
  ------------------------

  Automatic : constant Natural := 0;

  Default_Button_Width       : constant := 100;
  Default_Symbol_Button_Size : constant := 30;

  type Information is new Win32.INT_PTR; -- Large enough to hold an address

  No_Information : constant Information := 0;

  type Information_Array is array (Natural range <>) of Information;

  Empty_Information : constant Information_Array(1..0) := [];

  type Action_Routine is access procedure;


  ------------------------------
  -- Colours and colour modes --
  ------------------------------

  type Color_Mode is (Normal, Astronomy);

  procedure Set_Color_Mode (Mode : Color_Mode);

  function Get_Color_Mode return Color_Mode;

  subtype Color is Win32.Windef.COLORREF;

  -- Gdi colours
  Black   : constant Color := Win32.Wingdi.RGB (0,   0,   0);
  Gray    : constant Color := Win32.Wingdi.RGB (128, 128, 128);
  Brown   : constant Color := Win32.Wingdi.RGB (128, 64,  64);
  Red     : constant Color := Win32.Wingdi.RGB (192, 0,   0);
  Olive   : constant Color := Win32.Wingdi.RGB (128, 128, 0);
  Orange  : constant Color := Win32.Wingdi.RGB (255, 128, 0);
  Yellow  : constant Color := Win32.Wingdi.RGB (192, 192, 0);
  Green   : constant Color := Win32.Wingdi.RGB (0,   192, 0);
  Cyan    : constant Color := Win32.Wingdi.RGB (0,   192, 192);
  Blue    : constant Color := Win32.Wingdi.RGB (0,   0,   192);
  Magenta : constant Color := Win32.Wingdi.RGB (192, 0,   192);
  White   : constant Color := Win32.Wingdi.RGB (255, 255, 255);


  ---------------------------------
  -- Application and main window --
  ---------------------------------

  type Window_Metrics is record
    X_Position : Integer;
    Y_Position : Integer;
    Width      : Natural;
    Height     : Natural;
  end record;

  Default_Position : constant := Win32.Winuser.CW_USEDEFAULT;

  Default_Metrics : Window_Metrics := (Width      => Automatic,
                                       Height     => Automatic,
                                       X_Position => Default_Position,
                                       Y_Position => Default_Position);

  procedure Execute (Application_Name    : String;
                     Version             : String := "";
                     Startup_Routine     : not null access procedure;
                     Termination_Routine : access procedure := null;
                     Initial_Metrics     : Window_Metrics := Default_Metrics;
                     Always_Topmost      : Boolean := False);
  -- Creates the main window for the application.
  -- Metrics are stored persistently.
  -- Note that it does not return until either the main window is closed or the user calling the procedure Close.
  -- Code to setup the GUI interface should be placed into the Startup_Routine
  -- Code to extract the contents of Gui objects immediately before the gui is closed may be placed in the
  -- optional Termination routine

  procedure Change_Application_Name (Name : String);
  -- Changes the application's name that is displayed as part of the main window's title


  function Name_Of_Application return String;
  -- Returns the application's name


  function Get_Window_Metrics return Window_Metrics;
  -- Returns information about the main window


  procedure Set_Window_Metrics (X_Position    : Integer;
                                Y_Position    : Integer;
                                Window_Width  : Natural;
                                Window_Height : Natural);

  function Is_Visible (X_Position : Integer;
                       Y_Position : Integer;
                       Width      : Natural := 0;
                       Height     : Natural := 0) return Boolean;
  -- Returns true if the rectangle intersects with a Desktop Monitor
  -- Ie At least part of it can be seen.
  -- If Width and Height are both zero, the function returns true if
  -- the point is contained within a monitor.

  function Application_Is_Minimized return Boolean;

  function Application_Is_Maximized return Boolean;

  procedure Disable_Close_Button;

  procedure Close;

  procedure Set_Status_Line (Input_Text : String);


  ---------------
  -- Callbacks --
  ---------------

  procedure Define_Callback (Callback_Routine : Action_Routine);

  procedure Instigate_Callback;


  --------------------
  -- Mouse handling --
  --------------------

  type Mouse_Handler is access procedure (Point     : Win32.Windef.POINT;
                                          Mousecode : Win32.WPARAM);

  procedure Install_Mouse_Handler (Handler : Mouse_Handler);


  -----------------------
  -- Keyboard handling --
  -----------------------

  type Key_Event is (Key_Pressed, Key_Released);

  type Key_Code is new Win32.WPARAM;
  --  see Gui.Key_Codes for key type constants

  type Key_Handler is access procedure (Event   : Key_Event;
                                        Keycode : Key_Code);

  procedure Install_Key_Handler (Handler : Key_Handler);

  procedure Disable_Key_Handler;

  procedure Enable_Key_Handler;


  ------------------------------
  -- Message boxes and sounds --
  ------------------------------

  type Sound is (Standard_Sound, Asterisk, Exclamation, Hand, Question, Default);

  procedure Message_Box (Input_Message  : String;
                         Is_Exclamation : Boolean := True);

  procedure Beep (With_Sound : Sound := Standard_Sound);

  function Is_Confirmed (Question : String) return Boolean;


  ----------------------------
  -- File dialogs and shell --
  ----------------------------

  function Get_Input_Filename (Default_Extension     : String;
                               Extension_Description : String) return String;

  function Get_Output_Filename (Default_Extension     : String;
                                Extension_Description : String;
                                Initial_Filename      : String := "";
                                Default_Directory     : String := "") return String;

  procedure Shell_Open (File             : String;
                        Input_Parameters : String := "");


  -----------
  -- Pages --
  -----------

  type Page is private;

  type Pop_Up_Return is (Cancel, Ok);

  type Pop_Up_Termination is access procedure (Result : Pop_Up_Return);

  type Page_Styles is (Buttons_Fill_Horizontally,
                       Buttons_Fill_Vertically);

  type Page_Style is array (Page_Styles'range) of Boolean;

  Default_Page_Style : constant Page_Style := [others => False];

  function Create (Style   : Page_Style     := Default_Page_Style;
                   Handler : Action_Routine := null ) return Page;
  -- Creates a page that can later be added to the window using the procedure Add_Page
  -- The page action routine will be called whenever it becomes the current page

  function Add_Page (Title                : String;
                     Style                : Page_Style     := Default_Page_Style;
                     Handler              : Action_Routine := null;
                     Minimum_Button_Width : Natural        := Default_Button_Width) return Page;
  -- Adds a page to the window. This page is then accessed by the user via a tab control

  procedure Add_Page (Page_Item   : Page;
                      Input_Title : String);
  -- Adds an existing page to the window.
  -- The page was either created using Create or by Add_Page (but then subsequently removed from the window).
  -- This routine adds the page to the window and can then be accessed by the user via a tab control

  procedure Select_Page (Page_Item : Page);
  -- Causes the specified page to become the current (displayed) page
  -- (same effect as if the user had selected the page using the tab control

  procedure Remove_Page (Page_Item : Page);
  -- Removes the first occurrence of the page from the window.

  ------------------
  -- Pop-up pages --
  ------------------

  function Create (Style       : Page_Style := Default_Page_Style;
                   Handler     : Pop_Up_Termination;
                   Cancel_Text : String := "";
                   Ok_Text     : String := "") return Page;
  -- Creates pop-up page that cannot be accessed directly by the user.
  -- The page must be explicitly caused to pop-up by the program calling the following routine.

  procedure Pop_Up (Page_Item : Page);


  -----------------------
  -- Groups and layout --
  -----------------------

  type Group is private;

  type Orientation is (Horizontal, Vertical);

  type Expansion is (Fixed, Single, Double, Triple);

  type Aspect_Ratio is delta 0.001 range 0.0 .. 100.0;

  Unrestricted : constant Aspect_Ratio := 0.0;
  Square       : constant Aspect_Ratio := 1.0;

  -- Arrangement : Direction in which the elements are arranged.
  -- Expand      : Relative share of extra space along the parent's arrangement.
  --               Fixed retains the minimum size; Single, Double and Triple have weights 1, 2 and 3.
  -- Equal_Cells : All elements receive equally sized cells.
  -- Ratio       : Width divided by height of the group interior. Unrestricted disables the constraint.
  -- Frame       : Display a frame around the group.
  -- Title       : Optional frame title. A nonempty title implies Frame.
  -- These parameters apply to both group creation functions.

  function Create (Parent      : Page;
                   Arrangement : Orientation;
                   Expand      : Expansion    := Fixed;
                   Equal_Cells : Boolean      := True;
                   Ratio       : Aspect_Ratio := Unrestricted;
                   Frame       : Boolean      := False;
                   Title       : String       := "") return Group;

  function Create (Parent      : Group;
                   Arrangement : Orientation;
                   Expand      : Expansion    := Fixed;
                   Equal_Cells : Boolean      := True;
                   Ratio       : Aspect_Ratio := Unrestricted;
                   Frame       : Boolean      := False;
                   Title       : String       := "") return Group;

  procedure Space (Parent : Group);

  procedure Create_Label (Parent : Group; Input_Text : String);

  procedure Finish_Layout;


  -------------------
  -- Menu handling --
  -------------------

  type Menu_Kind is (Plain, Checked, Radio);

  type Menu is private;
  type Menu_Item is abstract tagged private;

  type Plain_Menu_Item is new Menu_Item with private;

  type Selection_Menu_Item is abstract new Menu_Item with private;
  procedure Set (Item : Selection_Menu_Item);
  function Is_Set (Item : Selection_Menu_Item) return Boolean;

  type Checked_Menu_Item is new Selection_Menu_Item with private;
  type Radio_Menu_Item is new Selection_Menu_Item with private;

  function Add_Menu (Input_Text : String) return Menu;

  function Add_Menu (Input_Text : String;
                     To_Menu    : Menu) return Menu;

  procedure Add_Menu_Separator (To_Menu : Menu);

  function Add_Menu_Item (Text    : String;
                          To_Menu : Menu;
                          Handler : access procedure (Item : Information);
                          Data    : Information := No_Information) return Plain_Menu_Item;

  function Add_Menu_Item (Text    : String;
                          To_Menu : Menu;
                          Handler : access procedure (Item : Information);
                          Data    : Information := No_Information) return Checked_Menu_Item;

  function Add_Menu_Item (Text    : String;
                          To_Menu : Menu) return Checked_Menu_Item;

  function Add_Menu_Item (Text    : String;
                          To_Menu : Menu;
                          Handler : access procedure (Item : Information);
                          Data    : Information := No_Information) return Radio_Menu_Item;
  -- Adds a radio item to the menu. By default the first item is set.
  -- This can be explicitly set using the procedure Set

  function Add_Menu_Item (Text    : String;
                          To_Menu : Menu) return Radio_Menu_Item;

  procedure Enable_Menubar;

  procedure Disable_Menubar;

  procedure Enable (Menu_Object : Menu);

  procedure Disable (Menu_Object : Menu);

  procedure Enable (Item : Menu_Item'class);

  procedure Disable (Item : Menu_Item'class);

  overriding procedure Set (Item : Checked_Menu_Item);

  procedure Clear (Item : Checked_Menu_Item);

  overriding procedure Set (Item : Radio_Menu_Item);

  function Setting (Menu_Object : Menu) return Natural;
  -- Returns the ordinal of the radio button currently selected
  -- Returns zero if there are no radio buttons
  --
  -- If this procedure is not used, the first radio item of the menu is set by default


  -------------------
  -- Control types --
  -------------------

  type Child is abstract tagged private;
  type Button is new Child with private;
  type Value_Box is new Child with private;
  type Progress_Bar is new Child with private;
  type List_View is new Child with private;
  type Text_View is new Child with private;
  type Track_Bar is new Child with private;
  type Edit_Box is abstract new Child with private;
  type Check_Box is new Child with private;
  type Combo_Box is abstract new Child with private;


  type Checked_Edit_Box is new Edit_Box with private;
  type Plain_Edit_Box is new Edit_Box with private;

  type Checked_Combo_Box is new Combo_Box with private;
  type Plain_Combo_Box is new Combo_Box with private;


  ------------------------------------------
  -- Functions available for all controls --
  ------------------------------------------

  function Is_Defined (Control : Child'class) return Boolean;
  -- Returns True if the specified child has been created

  procedure Hide (Control : Child'class);

  procedure Show (Control : Child'class);

  function Is_Hidden (Control : Child'class) return Boolean;

  procedure Enable (Control : Child'class);

  procedure Disable (Control : Child'class);

  function Is_Enabled (Control : Child'class) return Boolean;

  procedure Set_Action (Control : Child'class;
                        Handler : Action_Routine);

  procedure Set_Qualified_Action (Control : Child'class;
                                  Handler : access procedure (Item : Information);
                                  Data    : Information);

  procedure Set_Focus (Control : Child'class);

  ----------------------
  -- Button functions --
  ----------------------
  function Create (Parent        : Group;
                   Initial_Value : String := "";
                   Handler       : Action_Routine := null;
                   Expand        : Boolean := False;
                   Button_Size   : Natural := Default_Button_Width) return Button;

  type Button_Symbol is (Arrow_Up, Arrow_Down, Arrow_Left, Arrow_Right, Stop_Symbol, Cross_Symbol);

  function Create (Parent      : Group;
                   Symbol      : Button_Symbol;
                   Handler     : Action_Routine := null;
                   Expand      : Boolean := False;
                   Button_Size : Natural := Default_Symbol_Button_Size) return Button;

  type Button_Event is (Pressed, Released);

  type Button_Event_Handler is access procedure (Event : Button_Event);

  function Create (Parent      : Group;
                   Symbol      : Button_Symbol;
                   Handler     : not null Button_Event_Handler;
                   Expand      : Boolean := False;
                   Button_Size : Natural := Default_Symbol_Button_Size) return Button;

  procedure Set_Text (Control    : Button;
                      Input_Text : String);

  -------------------------
  -- Value Box functions --
  -------------------------
  function Create_Value (Parent        : Group;
                         Initial_Text  : String;
                         Minimum_Width : Positive := 90;
                         Expand        : Boolean := True) return Value_Box;

  procedure Set_Text (Box        : Value_Box;
                      Input_Text : String);

  ----------------------------
  -- Progress Bar functions --
  ----------------------------
  function Create (Parent : Group) return Progress_Bar;
  -- Creates a progress bar with a range 0..100 incrementing in steps of 10

  procedure Define_Range (Bar    : Progress_Bar;
                          Extent : Positive;
                          Step   : Positive := 1);

  procedure Report_Progress (Bar    : Progress_Bar;
                             Extent : Natural);

  procedure Increment_Progress (Bar : Progress_Bar);
  -- Increment the progress bar by a step

  procedure Set_Color (Bar        : Progress_Bar;
                       Text_Color : Color);

  -------------------------
  -- List View functions --
  -------------------------

  type Click_Kind is (Double_Click, Single_Click);

  type Color_Handler is access function (For_Information : Information) return Color;

  type Text_Handler is access function (For_Column       : Natural;
                                        With_Information : Information) return String;

  type Relation is (Less_Than, Equal_To, Greater_Than);

  type Sort_Routine is access function (For_Column         : Natural;
                                        First_Information  : Information;
                                        Second_Information : Information) return Relation;

  type Sort_Direction is (Forward, Backward);

  type Justification is (Left, Center, Right);

  type Column is record
    Position : Positive;
    List     : List_View;
  end record;

  function Create (Parent                : Group;
                   Get_Text              : access function (For_Column       : Natural;
                   With_Information      : Information) return String;
                   Get_Color             : Color_Handler := null;
                   Compare               : Sort_Routine := null;
                   Click_Handler         : access procedure (Item : Information) := null;
                   Click                 : Click_Kind := Double_Click;
                   Use_Proportional_Font : Boolean := True;
                   Color_Background      : Boolean := False;
                   Minimum_Width         : Positive := 240;
                   Minimum_Height        : Positive := 120) return List_View;

  procedure Add_Gridlines (View : List_View);

  procedure Remove_Gridlines (View : List_View);

  function Add_Column (View        : List_View;
                       Input_Title : String := "";
                       Width       : Natural := Automatic;
                       Alignment   : Justification := Left) return Column;

  procedure Set_Title (Column_Item : Column;
                       Input_Title : String);

  procedure Set_Width (Column_Item : Column;
                       Width       : Natural);

  function Width_Of (Column_Item : Column) return Natural;

  procedure Sort (Column_Item : Column;
                  Direction   : Sort_Direction);

  procedure Remove_Last_Column (View : List_View);

  function Number_Of_Columns_Of (View : List_View) return Natural;

  procedure Add_To (View         : List_View;
                    Item_Ordinal : Positive := 1;
                    Data         : Information);

  procedure Add_Data (View : List_View;
                      Data : Information) with Inline => True;

  procedure Notify_Item_Update (View         : List_View;
                                Item_Ordinal : Positive);

  procedure Remove_From (View         : List_View;
                         Item_Ordinal : Positive := 1);

  procedure Remove_Data (View : List_View;
                         Data : Information);

  procedure Remove_All_From (View : List_View);

  procedure Reserve_Space_For (View   : List_View;
                               Amount : Positive);

  function Visible_Region_Of (View : List_View) return Natural;
  -- Returns how many items can be seen in the list view.

  procedure Make_Visible_In (View         : List_View;
                             Item_Ordinal : Positive := 1);

  procedure Make_Last_Visible_In (View : List_View) with Inline => True;

  function Selected_Information_From (View : List_View) return Information_Array;

  procedure Freeze (View : List_View);

  procedure Thaw (View : List_View);

  -------------------------
  -- Text View functions --
  -------------------------
  function Create (Parent         : Group;
                   Word_Wrapping  : Boolean := False;
                   Minimum_Width  : Positive := 240;
                   Minimum_Height : Positive := 120) return Text_View;

  procedure Append_To (View           : Text_View;
                       Text           : String;
                       Text_Color     : Color := Black;
                       Ensure_Visible : Boolean := True);

  procedure Append_Line_To (View           : Text_View;
                            Text           : String;
                            Text_Color     : Color := Black;
                            Ensure_Visible : Boolean := True);

  procedure Clear (View : Text_View);

  -------------------------
  -- Track Bar functions --
  -------------------------
  function Create (Parent        : Group;
                   Handler       : Action_Routine := null;
                   Minimum_Width : Positive := 160) return Track_Bar;

  function Create (Parent         : Group;
                   Direction      : Orientation;
                   Handler        : Action_Routine := null;
                   Minimum_Length : Positive := 160) return Track_Bar;

  procedure Define_Range (Bar    : Track_Bar;
                          Extent : Positive);

  procedure Define_Limits (Bar     : Track_Bar;
                           Minimum : Natural;
                           Maximum : Natural);

  procedure Define_Tic_Frequency (Bar       : Track_Bar;
                                  Frequency : Natural);

  procedure Set_Position (Bar            : Track_Bar;
                          Input_Position : Natural);

  function Get_Position (Bar : Track_Bar) return Natural;

  ------------------------
  -- Edit Box functions --
  ------------------------
  function Create (Parent        : Group;
                   Initial_Text  : String := "";
                   Is_Modifiable : Boolean := False;
                   Minimum_Width : Positive := 90;
                   Title         : String := "") return Plain_Edit_Box;

  procedure Set_Text (Box        : Edit_Box'class;
                      Input_Text : String);

  function Text_Size_Of (Input_Text : String) return Natural;

  function Contents_Of (Box : Edit_Box'class) return String;

  function Create  (Parent_Page   : Page;
                    Title         : String;
                    Initial_Text  : String;
                    Handler       : Action_Routine := null;
                    Is_Password   : Boolean := False;
                    Is_Modifiable : Boolean := True;
                    Size          : Natural := Automatic;
                    Title_Size    : Natural := Automatic) return Checked_Edit_Box;

  function Is_Checked (Box : Checked_Edit_Box) return Boolean;

  procedure Set (Box : Checked_Edit_Box);

  procedure Clear (Box : Checked_Edit_Box);

  -------------------------
  -- Check Box functions --
  -------------------------
  function Create (Parent      : Group;
                   Input_Title : String;
                   Handler     : Action_Routine := null) return Check_Box;

  function Is_Checked (Box : Check_Box) return Boolean;

  procedure Set (Box : Check_Box);

  procedure Clear (Box : Check_Box);

  -------------------------
  -- Combo Box functions --
  -------------------------
  type Combo_Styles is (Sorted,
                        Modifiable);

  type Combo_Style is array (Combo_Styles'range) of Boolean;

  Default_Combo_Style : constant Combo_Style := [Sorted => True, others => False];

  -- Minimum_Width reserves space for the longest expected entry.
  function Create (Parent        : Group;
                   Handler       : Action_Routine := null;
                   Style         : Combo_Style := Default_Combo_Style;
                   Minimum_Width : Positive := 100;
                   Title         : String := "") return Plain_Combo_Box;

  procedure Add_Text (Box        : Combo_Box'class;
                      Input_Text : String);

  procedure Insert_Text (Box        : Combo_Box'class;
                         At_Index   : Natural;
                         Input_Text : String);

  procedure Remove_Text (Box        : Combo_Box'class;
                         Input_Text : String);

  function Contents_Of (Box : Combo_Box'class) return String;

  procedure Clear_Contents_Of (Box : Combo_Box'class);

  procedure Select_First (Box : Combo_Box'class);

  procedure Select_Text (Box        : Combo_Box'class;
                         Input_Text : String);

  procedure Deselect (Box : Combo_Box'class);

  function Create (Parent_Page : Page;
                   Title       : String;
                   Handler     : Action_Routine := null;
                   Style       : Combo_Style := Default_Combo_Style;
                   Size        : Natural := Automatic;
                   Title_Size  : Natural := Automatic) return Checked_Combo_Box;

  function Is_Checked (Box : Checked_Combo_Box) return Boolean;

  procedure Set (Box : Checked_Combo_Box);

  procedure Clear (Box : Checked_Combo_Box);

  ---------------------
  -- Detached Window --
  ---------------------

  type Detached_Window is private;

  Image_Decode_Error : exception;

  type Detached_Close_Callback is access procedure (Metrics : Window_Metrics);

  function Create (Title   : String;
                   Metrics : Window_Metrics := Default_Metrics) return Detached_Window;

  procedure Show (Window : Detached_Window;
                  Data   : Ada.Streams.Stream_Element_Array);

private
  subtype Color_Intensity is Natural range 0 .. 255;

  procedure Set_Text_Intensity (Intensity : Color_Intensity);
  -- Defines the Astronomy text intensity before Execute.

  type Menu_Information;
  type Menu is access all Menu_Information;

  type Menu_Item_Information;
  type Menu_Item_Access is access Menu_Item_Information;

  type Menu_Item is abstract tagged record
    The_Menu_Item : Menu_Item_Access;
  end record;

  type Plain_Menu_Item is new Menu_Item with null record;

  type Selection_Menu_Item is new Menu_Item with null record;

  type Checked_Menu_Item is new Selection_Menu_Item with null record;

  type Radio_Menu_Item is new Selection_Menu_Item with null record;

  type Group_Information;
  type Group is access Group_Information;

  type Page_Information;
  type Page is access all Page_Information;

  type Child_Information;
  type Child_Information_Ptr is access all Child_Information;

  type Child is abstract tagged record
    Ptr : Child_Information_Ptr;
  end record;

  type Button is new Child with null record;
  type Value_Box is new Child with null record;
  type Progress_Bar is new Child with null record;
  type List_View is new Child with null record;
  type Text_View is new Child with null record;
  type Track_Bar is new Child with null record;
  type Edit_Box is abstract new Child with null record;
  type Check_Box is new Child with null record;
  type Combo_Box is abstract new Child with null record;

  type Checked_Edit_Box is new Edit_Box with null record;
  type Plain_Edit_Box is new Edit_Box with null record;

  type Checked_Combo_Box is new Combo_Box with null record;
  type Plain_Combo_Box is new Combo_Box with null record;

  procedure Delete_Menu_Item (Item : Radio_Menu_Item);

  procedure Dispose_Menu_Item (Item : in out Radio_Menu_Item);

  procedure Create (Title               : String;
                    Termination_Routine : Action_Routine;
                    Metrics             : Window_Metrics;
                    Always_Topmost      : Boolean);
  -- Creates the main window for the application.

  function Get_Persistent_Window_Metrics return Window_Metrics;

  type Detached_Window_Information;
  type Detached_Window is access all Detached_Window_Information;

  function Create (Title    : String;
                   Metrics  : Window_Metrics := Default_Metrics;
                   On_Close : Detached_Close_Callback := null) return Detached_Window;

end Gui_2;
