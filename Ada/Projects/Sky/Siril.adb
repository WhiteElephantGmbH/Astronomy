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

with Ada.Text_IO;
with Directory;
with File;
with Text;

package body Siril is

  procedure Open (Progress : Progress_Handler := null) is
  begin
    SI.Open (Progress);
    SI.Execute ("requires " & Minimum_Version);
  end Open;


  procedure Check_Directory (Name : String) is
  begin
    if not Directory.Exists (Name) then
      raise Name_Error with Name & " not found";
    end if;
  end Check_Directory;


  procedure Check_File (Name : String) is
  begin
    if not File.Exists (Name) then
      raise Name_Error with Name & " not found";
    end if;
  end Check_File;


  procedure Change_Directory (Name : String) is
  begin
    Check_Directory (Name);
    SI.Execute ("cd " & Name);
  end Change_Directory;


  procedure Convert_Dark (Destination : String) is
  begin
    Check_Directory (File.Containing_Directory_Of (Destination));
    SI.Execute ("convert dark -out=" & Destination);
  end Convert_Dark;


  procedure Stack_Dark (Output : String) is
  begin
    SI.Execute ("stack dark median -nonorm -out=" & Output);
  end Stack_Dark;


  procedure Convert_Flat (Destination : String) is
  begin
    Check_Directory (File.Containing_Directory_Of (Destination));
    SI.Execute ("convert flat -out=" & Destination);
  end Convert_Flat;


  procedure Stack_Flat (Output : String) is
  begin
    SI.Execute ("stack flat median -norm=mul -out=" & Output);
  end Stack_Flat;


  procedure Load (File_Name : String) is
  begin
    Check_File (File_Name);
    SI.Execute ("load " & File_Name);
  end Load;


  function Brightness_Of (Mean_Image : String) return Brightness is
    Full_Scale : constant Long_Float := 65535.0;
  begin
    return Brightness(Long_Float'value(Mean_Image) / Full_Scale);
  end Brightness_Of;


  function Mean_Brightness return Brightness is
    Has_Mean : Boolean := False;
    Maximum  : Brightness := 0.0;

    procedure Read_Mean (Message : String) is
      Label    : constant String := "Mean:";
      Location : constant Natural := Text.Location_Of (Label, Message);
    begin
      if Location /= Text.Not_Found then
        declare
          Field  : constant String := Message(Location + Label'length .. Message'last);
          Values : constant Text.Strings := Text.Strings_Of (Field, Separator => ',');
        begin
          if Values.Count = 0 then
            raise Program_Error with "Missing Siril mean value";
          end if;
          Maximum := Brightness'max(Maximum, Brightness_Of (Values.First));
          Has_Mean := True;
        end;
      end if;
    end Read_Mean;

  begin -- Mean_Brightness
    SI.Execute (Command => "stat", Log_Handler => Read_Mean'access);
    if not Has_Mean then
      raise Program_Error with "Missing Siril image statistics";
    end if;
    return Maximum;
  end Mean_Brightness;


  function Maximum_Mean_Brightness (Sequence_Name : String;
                                    Work_Area     : String;
                                    Count         : Positive) return Brightness is
    package IO renames Ada.Text_IO;

    Output_Name : constant String := "image_statistics";
    Extension   : constant String := "csv";
    Filename    : constant String := File.Composure (Work_Area, Output_Name, Extension);
    The_File    : IO.File_Type;
    Seen        : array (1 .. Count) of Boolean := [others => False];
    Maximum     : Brightness := 0.0;

    function Fields_Of (Line : String) return Text.Strings is
      Fields : String := Line;
    begin
      for Symbol of Fields loop
        if Symbol = Ascii.Ht then
          Symbol := ' ';
        end if;
      end loop;
      return Text.Strings_Of (Fields, Separator => ' ');
    end Fields_Of;

  begin -- Maximum_Mean_Brightness
    File.Delete (Filename);
    SI.Execute ("seqstat " & Sequence_Name & ' ' & Output_Name & '.' & Extension & " basic");
    IO.Open (The_File, IO.In_File, Filename);
    declare
      Header : constant Text.Strings := Fields_Of (IO.Get_Line (The_File));
    begin
      if Header.Count /= 8 or else Header(1) /= "image" or else Header(2) /= "chan" or else Header(3) /= "mean" then
        raise Program_Error with "Invalid Siril statistics header";
      end if;
    end;
    while not IO.End_Of_File (The_File) loop
      declare
        Values : constant Text.Strings := Fields_Of (IO.Get_Line (The_File));
      begin
        if Values.Count /= 8 then
          raise Program_Error with "Invalid Siril statistics row";
        end if;
        declare
          Index : constant Positive := Positive'value(Values(1));
          Mean  : constant Brightness := Brightness_Of (Values(3));
        begin
          Seen(Index) := True;
          Maximum := Brightness'max(Maximum, Mean);
        end;
      end;
    end loop;
    IO.Close (The_File);
    if (for some Item of Seen => not Item) then
      raise Program_Error with "Incomplete Siril sequence statistics";
    end if;
    return Maximum;
  exception
  when others =>
    if IO.Is_Open (The_File) then
      IO.Close (The_File);
    end if;
    raise;
  end Maximum_Mean_Brightness;


  procedure Auto_Stretch is
  begin
    SI.Execute ("autostretch");
  end Auto_Stretch;


  procedure Convert_Light (Destination : String) is
  begin
    Check_Directory (File.Containing_Directory_Of (Destination));
    SI.Execute ("convert light -out=" & Destination);
  end Convert_Light;


  First_Light_Filename : constant String := "light_00001.fit";
  Calibrated_Prefix    : constant String := "pp_";

  procedure Calibrate_Light (Dark         : String;
                             Flat         : String;
                             Single_Image : Boolean := False) is
    Command : constant String := (if Single_Image then "calibrate_single " & First_Light_Filename
                                                   else "calibrate light");
  begin
    Check_File (Dark);
    Check_File (Flat);
    SI.Execute (Command & " -dark=" & Dark & " -flat=" & Flat
              & " -cc=dark 3 3 -equalize_cfa -debayer -prefix=" & Calibrated_Prefix);
  end Calibrate_Light;


  procedure Load_First_Light is
  begin
    SI.Execute ("load " & Calibrated_Prefix & First_Light_Filename);
  end Load_First_Light;


  procedure Register_Light is
  begin
    SI.Execute ("setref pp_light_ 1");
    SI.Execute ("register pp_light_");
  end Register_Light;


  Stacked_Light_Filename : constant String := "stacked_light.fit";

  procedure Stack_Light is
  begin
    SI.Execute ("stack r_pp_light_ mean winsorized 3 3 -norm=addscale -out=" & Stacked_Light_Filename);
  end Stack_Light;


  procedure Load_Stacked_Light is
  begin
    SI.Execute ("load " & Stacked_Light_Filename);
  end Load_Stacked_Light;


  function Ra_Image_Of (Direction : Space.Direction) return String is
    Image    : constant String := Space.Ra_Image_Of (Direction);     -- [d]dhddmdd.dds
    Ra_Image : String := '0' & Image(Image'first .. Image'last - 4); -- 0[d]dhddmdd
  begin
    Ra_Image(Ra_Image'last - 2) := ':'; -- replace m
    Ra_Image(Ra_Image'last - 5) := ':'; -- replace h
    return Ra_Image(Ra_Image'last - 7 .. Ra_Image'last);
  end Ra_Image_Of;


  function Dec_Image_Of (Direction : Space.Direction) return String is
    Image     : constant String    := Text.Ansi_Of_Utf8 (Space.Dec_Image_Of (Direction)); -- s[d]d°dd'dd".d
    Sign      : constant Character := Image(Image'first);                                 -- +|-
    Dec_Image : String := '0' & Image(Image'first + 1 .. Image'last - 3);                 -- 0[d]d°dd'dd
  begin
    Dec_Image(Dec_Image'last - 2) := ':'; -- replace '
    Dec_Image(Dec_Image'last - 5) := ':'; -- replace °
    return Sign & Dec_Image(Dec_Image'last - 7 .. Dec_Image'last);
  end Dec_Image_Of;


  procedure Plate_Solve (Direction            : Space.Direction;
                         Focal_Length         : Units.Focal_Length;
                         Pixel_Size           : Units.Pixel_Size;
                         Preserve_Orientation : Boolean := False) is
    RA  : constant String := Ra_Image_Of (Direction);
    Dec : constant String := Dec_Image_Of (Direction);
    use type Units.Focal_Length;
    use type Units.Pixel_Size;
  begin
    SI.Execute ("platesolve " & RA & " " & Dec & " -focal=" & Focal_Length & " -pixelsize=" & Pixel_Size
                & (if Preserve_Orientation then " -force -noflip" else ""));
  end Plate_Solve;


  procedure Remove_Background is
  begin
    SI.Execute ("subsky -rbf -samples=20 -tolerance=2.0 -smooth=0.5");
  end Remove_Background;


  procedure Calibrate_Color is
  begin
    SI.Execute ("spcc");
  end Calibrate_Color;


  procedure Transfer (Tones : Units.Tones) is
    use type Units.Tone;
  begin
    SI.Execute ("mtf " & Tones.Shadows & " " & Tones.Midtones & " " & Tones.Highlights);
  end Transfer;


  procedure Set (Saturation : Units.Saturation) is
    use type Units.Saturation_Amount;
    use type Units.Saturation_Multiplier;
  begin
    SI.Execute ("satu " & Saturation.Amount & " " & Saturation.Multiplier);
  end Set;


  procedure Save_Jpeg (File_Name : String) is
  begin
    SI.Execute ("savejpg " & File_Name);
  end Save_Jpeg;


  procedure Save_Fits (Filename : String) is
  begin
    SI.Execute ("save " & Filename);
  end Save_Fits;


  procedure Close_Image is
  begin
    SI.Execute ("close");
  end Close_Image;


  procedure Close renames SI.Close;

  procedure Close_Immediate renames SI.Abort_And_Close;

end Siril;
