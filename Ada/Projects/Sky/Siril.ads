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

with Siril_Interface;
with Space;
with Units;

generic
  with package SI is new Siril_Interface (<>);
package Siril is

  Minimum_Version : constant String := "1.4.6";

  subtype Percent is SI.Percent;

  Start    : constant Percent := Percent'first;
  Complete : constant Percent := Percent'last;

  subtype Progress_Handler is SI.Progress_Handler;

  procedure Open (Progress : Progress_Handler := null);
  -- Starts Siril and establishes the command interface.

  procedure Change_Directory (Name : String);
  -- Changes Siril's current working directory.
  -- raises Name_Error if the source directory does not exist

  procedure Convert_Dark (Destination : String);
  -- Converts the dark images to FITS files.

  procedure Stack_Dark (Output : String);
  --  Stacks the dark images without normalization.

  procedure Convert_Flat (Destination : String);
  -- Converts the flat images to FITS files.

  procedure Stack_Flat (Output : String);
  -- Stacks the flat images with multiplicative normalization.

  procedure Load (File_Name : String);
  -- Loads an individual image - full path including extension required!

  subtype Brightness is Long_Float range 0.0 .. 1.0;

  function Mean_Brightness return Brightness;
  -- Maximum of the channel means of the loaded image, normalized to 0.0 .. 1.0.

  function Maximum_Mean_Brightness (Sequence_Name : String;
                                    Work_Area     : String;
                                    Count         : Positive) return Brightness;
  -- Maximum of the channel means of all images in the sequence.
  -- Work_Area must be Siril's current working directory.

  procedure Auto_Stretch;
  -- Applies an automatic stretch to the loaded image.

  procedure Convert_Light (Destination : String);
  -- Converts the light images to FITS files.
  -- raises Name_Error if the destination directory does not exist

  procedure Calibrate_Light (Dark         : String;
                             Flat         : String;
                             Single_Image : Boolean := False);
  -- Calibrates the light images using the specified dark and flat masters.
  -- raises Name_Error Dark or Flat files do not exist

  procedure Load_First_Light;
  -- Loads the calibrated first light image.

  procedure Register_Light;
  -- Registers the calibrated light images against the first image of the sequence.

  procedure Stack_Light;
  -- Stacks the registered light images.

  procedure Load_Stacked_Light;
  -- Loads the stacked light image for further processing.

  procedure Plate_Solve (Direction            : Space.Direction;
                         Focal_Length         : Units.Focal_Length;
                         Pixel_Size           : Units.Pixel_Size;
                         Preserve_Orientation : Boolean := False);
  -- Determines the image position and scale by plate solving the loaded image.
  -- Preserve_Orientation forces a fresh solution without flipping the camera image.

  procedure Remove_Background;
  -- Removes the background gradient from the image.

  procedure Calibrate_Color;
  -- Performs spectrophotometric color calibration.

  procedure Transfer (Tones : Units.Tones);
  -- Applies the specified tone transfer to the image.

  procedure Set (Saturation : Units.Saturation);
  -- Applies the specified saturation settings to the image.

  procedure Save_Jpeg (File_Name : String);
  -- Saves the processed image as a JPEG file - no extension!

  procedure Save_Fits (Filename : String);
  -- Saves the processed image as a FITS file - no extension!

  procedure Close_Image;
  -- Closes the current image and sequence without terminating Siril.

  procedure Close;
  -- Closes Siril and terminates the Siril session.

  procedure Close_Immediate;
  -- Aborts the current Siril session and closes Siril.

  Name_Error           : exception;
  Not_Enough_Stars     : exception renames SI.Not_Enough_Stars;
  Plate_Solving_Failed : exception renames SI.Plate_Solving_Failed;
  Aborted              : exception renames SI.Aborted;

end Siril;
