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

with Directory;
with File;
with Rt;
with Text;

package body Image is

  Pictures_Folder : constant String := "D:\Pictures\";

  Processor_Directory : constant String := Pictures_Folder & "Processor";
  Work_Directory      : constant String := Processor_Directory & "\Siril";
  LIGHT_Directory     : constant String := Work_Directory & "\LIGHT";

  Cover_Directory    : constant String := Work_Directory & "\cover";
  Incoming_Directory : constant String := Work_Directory & "\incoming";

  Source : constant String := "\Image";


  The_Camera_Model : Units.Camera_Model := Units.Unknown_Camera;

  procedure Set (Camera_Model : Units.Camera_Model) is
  begin
    The_Camera_Model := Camera_Model;
  end Set;

  function Raw_File_Extension return String is ('.' & Units.Extension (The_Camera_Model));


  function Name_Of (Filename : String;
                    Index    : Number) return String is
    pragma Assert (Number'last < 10000);
    Leeding_Zeros : constant String := "000";
    Name_Index    : constant String := Leeding_Zeros & Text.Trimmed (Index'image);
  begin
    return Filename & '_' & Name_Index(Name_Index'last - Leeding_Zeros'length .. Name_Index'last) & Raw_File_Extension;
  end Name_Of;


  function Collector_Directory return String is (Processor_Directory & "\Collector");

  function Collector_Filename (Index : Number) return String is (Name_Of (Collector_Directory & Source, Index));

  function LIGHT_Filename (Index : Number) return String is (Name_Of (LIGHT_Directory & Source, Index));

  function First_LIGHT_Filename return String is (Collector_Filename (Number'first));


  function Cover_Work_Directory return String is
  begin
    Directory.Create (Cover_Directory);
    return Cover_Directory;
  end Cover_Work_Directory;


  function Cover_Filename return String is (Cover_Directory & "\dark_00001.fit");


  function Darks_Work_Directory return String is
    Work_Directory_For_Darks : constant String := Collector_Directory & "/darks";
  begin
    Directory.Create (Work_Directory_For_Darks);
    return Work_Directory_For_Darks;
  end Darks_Work_Directory;


  function Flats_Work_Directory return String is
    Work_Directory_For_Flats : constant String := Collector_Directory & "/flats";
  begin
    Directory.Create (Work_Directory_For_Flats);
    return Work_Directory_For_Flats;
  end Flats_Work_Directory;


  function Cleared return Boolean is
    Max_Retries : constant := 100;
    Retry_Delay : constant Duration := 0.1;
    Retry_Count : Natural := 0;
  begin
    loop
      begin
        Directory.Delete (Collector_Directory);
        Directory.Delete (Work_Directory);
        exit;
      exception
      when File.In_Use =>
        if Retry_Count = Max_Retries then
          return False;
        end if;
        Retry_Count := @ + 1;
        Rt.Wait (Retry_Delay);
      end;
    end loop;
    Directory.Create (Collector_Directory);
    Directory.Create (LIGHT_Directory);
    return True;
  end Cleared;


  procedure Move (From : Number;
                  To   : Number) is
  begin
    for The_Index in From .. To loop
      File.Rename (Old_Name => Collector_Filename (The_Index),
                   New_Name => LIGHT_Filename (The_Index));
    end loop;
  end Move;


  function Darks_Directory return String is (Processor_Directory & "\Darks");

  function Flats_Directory return String is (Processor_Directory & "\Flats");

  Stacked_Suffix : constant String := "_stacked.fit";

  function Darks_Filename (Id : String) return String is (Darks_Directory & '\' & Id & Stacked_Suffix);

  function Flats_Filename (Id : String) return String is (Flats_Directory & '\' & Id & Stacked_Suffix);


  function Raw_Directory return String is (Incoming_Directory & "\raw");

  function Registration_Directory return String is (Incoming_Directory & "\pair");

  function Stack_Directory return String is (Work_Directory & "\stack");

  function Plate_Name return String is ("plate");

  function Plate_Filename return String is (Registration_Directory & '\' & Plate_Name & ".fit");


  function Cleared_Incoming return Boolean is
    Max_Retries : constant := 100;
    Retry_Delay : constant Duration := 0.1;
    Retry_Count : Natural := 0;
  begin
    loop
      begin
        Directory.Delete (Incoming_Directory);
        return True;
      exception
      when File.In_Use =>
        if Retry_Count = Max_Retries then
          return False;
        end if;
        Retry_Count := @ + 1;
        Rt.Wait (Retry_Delay);
      end;
    end loop;
  end Cleared_Incoming;


  procedure Prepare_Light (Index : Number) is
  begin
    if not Cleared_Incoming then
      raise File.In_Use with "Incoming work area not cleared";
    end if;
    Directory.Create (Raw_Directory);
    Directory.Create (Registration_Directory);
    Directory.Create (Stack_Directory);
    File.Copy (Source_Name => LIGHT_Filename (Index),
               Target_Name => Name_Of (Raw_Directory & Source, Index));
  end Prepare_Light;


  function Registered_Filename (Index : Number) return String is
    Digits_Of_Index : constant String := "0000" & Text.Trimmed (Index'image);
  begin
    return Stack_Directory & "\r_pp_light_" & Digits_Of_Index(Digits_Of_Index'last - 4 .. Digits_Of_Index'last)
                               & ".fit";
  end Registered_Filename;


  function Reference_Filename return String is (Registered_Filename (1));


  First_Filename  : constant String := Registration_Directory & "\pp_light_00001.fit";
  Second_Filename : constant String := Registration_Directory & "\pp_light_00002.fit";
  Registered_Fit  : constant String := Registration_Directory & "\r_pp_light_00002.fit";


  procedure Preserve_Reference is
  begin
    File.Copy (First_Filename, Reference_Filename);
  end Preserve_Reference;


  procedure Prepare_Registration is
  begin
    File.Rename (Old_Name => First_Filename,
                 New_Name => Second_Filename);
    File.Copy (Reference_Filename, First_Filename);
  end Prepare_Registration;


  function Moved_Registered_Light (Index : Number) return Boolean is
  begin
    if File.Exists (Registered_Fit) then
      File.Rename (Old_Name => Registered_Fit,
                   New_Name => Registered_Filename (Index));
      return True;
    end if;
    return False;
  end Moved_Registered_Light;


  procedure Reset_Stack_Sequence is
  begin
    File.Delete (Stack_Directory & "\r_pp_light_.seq");
  end Reset_Stack_Sequence;


  function Siril_Work_Directory return String is (Work_Directory);

  function Siril_LIGHT_Directory return String is (LIGHT_Directory);


  function Picture_Name return String is ("Picture");

  function Fits_Name return String is (Picture_Name & ".fit");

  function Fits_Filename return String is (Work_Directory & '\' & Fits_Name);

  procedure Delete_Fits is
  begin
    File.Delete (Fits_Filename);
  end Delete_Fits;


  function Jpeg_Name return String is (Picture_Name & ".jpg");

  function Jpeg_Filename return String is (Work_Directory & '\' & Jpeg_Name);


  function Cleared_Renderer return Boolean is
    Max_Retries : constant := 100;
    Retry_Delay : constant Duration := 0.1;
    Retry_Count : Natural := 0;
  begin
    loop
      begin
        Directory.Delete (Renderer_Work_Directory);
        exit;
      exception
      when File.In_Use =>
        if Retry_Count = Max_Retries then
          return False;
        end if;
        Retry_Count := @ + 1;
        Rt.Wait (Retry_Delay);
      end;
    end loop;
    Directory.Create (Renderer_Work_Directory);
    return True;
  end Cleared_Renderer;


  function Copied_Fits return Boolean is
  begin
    if Cleared_Renderer then
      File.Copy (Fits_Filename, Renderer_Fits_Filename);
      return True;
    end if;
    return False;
  end Copied_Fits;


  function Renderer_Work_Directory return String is (Pictures_Folder & "Renderer");

  function Renderer_Fits_Filename return String is (Renderer_Work_Directory & '\' & Fits_Name);

  function Renderer_Jpeg_Filename return String is (Renderer_Work_Directory & '\' & Jpeg_Name);

end Image;
