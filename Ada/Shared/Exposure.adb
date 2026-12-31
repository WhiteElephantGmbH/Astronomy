-- *********************************************************************************************************************
-- *                       (c) 2025 .. 2026 by White Elephant GmbH, Schaffhausen, Switzerland                          *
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

with Text;

package body Exposure is

  function Value (Image : String) return Item is
    Is_Exact     : constant Boolean := not Text.Found ('.', Image);
    Parts        : constant Text.Strings := Text.Strings_Of (Image, Separator => '/', Purge => False);
    The_Duration : Duration;
    Force_Timer  : Boolean := False;
  begin
    The_Duration := Duration'value(Parts(1));
    case Parts.Count is
    when 1 =>
      Force_Timer := Text.Found ('.', Image);
    when 2 =>
      The_Duration := @ / Duration'value(Parts(2));
    when others =>
      raise Unknown;
    end case;
    return The_Item : Item do
      The_Item := Value (The_Duration, Is_Exact, Force_Timer);
    end return;
  exception
  when others =>
    raise Unknown with Image;
  end Value;


  function Value (The_Time    : Duration;
                  Is_Exact    : Boolean;
                  Force_Timer : Boolean := False) return Item is
    Tus      : constant Natural := Natural(The_Time * 1_000_000.0); -- in Microseconds
    The_Tv   : Tv;
    The_Item : Item;
  begin
    The_Item.Time_Value := The_Time;
    case Tus is
    when 30_000_000 =>
      The_Tv := Tv_30_S;
    when 25_000_000 =>
      The_Tv := Tv_25_S;
    when 20_000_000 =>
      The_Tv := Tv_20_S;
    when 15_000_000 =>
      The_Tv := Tv_15_S;
    when 13_000_000 =>
      The_Tv := Tv_13_S;
    when 10_000_000 =>
      The_Tv := Tv_10_S;
    when 8_000_000 =>
      The_Tv := Tv_8_S;
    when 6_000_000 =>
      The_Tv := Tv_6_S;
    when 5_000_000 =>
      The_Tv := Tv_5_S;
    when 4_000_000 =>
      The_Tv := Tv_4_S;
    when 3_200_000 =>
      The_Tv := Tv_3_2_S;
    when 2_500_000 =>
      The_Tv := Tv_2_5_S;
    when 2_000_000 =>
      The_Tv := Tv_2_S;
    when 1_600_000 =>
      The_Tv := Tv_1_6_S;
    when 1_300_000 =>
      The_Tv := Tv_1_3_S;
    when 1_000_000 =>
      The_Tv := Tv_1_S;
    when 0_800_000 =>
      The_Tv := Tv_0_8_S;
    when 0_600_000 =>
      The_Tv := Tv_0_6_S;
    when 0_500_000 =>
      The_Tv := Tv_0_5_S;
    when 0_400_000 =>
      The_Tv := Tv_0_4_S;
    when 0_300_000 =>
      The_Tv := Tv_0_3_S;
    when 0_250_000 =>
      The_Tv := Tv_D_4_S;
    when 0_200_000 =>
      The_Tv := Tv_D_5_S;
    when 0_166_666 =>
      The_Tv := Tv_D_6_S;
    when 0_125_000 =>
      The_Tv := Tv_D_8_S;
    when 0_100_000 =>
      The_Tv := Tv_D_10_S;
    when 0_076_923 =>
      The_Tv := Tv_D_13_S;
    when 0_066_666 =>
      The_Tv := Tv_D_15_S;
    when 0_050_000 =>
      The_Tv := Tv_D_20_S;
    when 0_040_000 =>
      The_Tv := Tv_D_25_S;
    when 0_033_333 =>
      The_Tv := Tv_D_30_S;
    when 0_025_000 =>
      The_Tv := Tv_D_40_S;
    when 0_020_000 =>
      The_Tv := Tv_D_50_S;
    when 0_016_666 =>
      The_Tv := Tv_D_60_S;
    when 0_012_500 =>
      The_Tv := Tv_D_80_S;
    when 0_010_000 =>
      The_Tv := Tv_D_100_S;
    when 0_008_000 =>
      The_Tv := Tv_D_125_S;
    when 0_006_250 =>
      The_Tv := Tv_D_160_S;
    when 0_005_000 =>
      The_Tv := Tv_D_200_S;
    when 0_004_000 =>
      The_Tv := Tv_D_250_S;
    when 0_003_125 =>
      The_Tv := Tv_D_320_S;
    when 0_002_500 =>
      The_Tv := Tv_D_400_S;
    when 0_002_000 =>
      The_Tv := Tv_D_500_S;
    when 0_001_562 =>
      The_Tv := Tv_D_640_S;
    when 0_001_250 =>
      The_Tv := Tv_D_800_S;
    when 0_001_000 =>
      The_Tv := Tv_D_1000_S;
    when 0_000_800 =>
      The_Tv := Tv_D_1250_S;
    when 0_000_625 =>
      The_Tv := Tv_D_1600_S;
    when 0_000_500 =>
      The_Tv := Tv_D_2000_S;
    when 0_000_400 =>
      The_Tv := Tv_D_2500_S;
    when 0_000_312 =>
      The_Tv := Tv_D_3200_S;
    when 0_000_250 =>
      The_Tv := Tv_D_4000_S;
    when 0_000_200 =>
      The_Tv := Tv_D_5000_S;
    when 0_000_156 =>
      The_Tv := Tv_D_6400_S;
    when 0_000_125 =>
      The_Tv := Tv_D_8000_S;
    when 0_000_100 =>
      The_Tv := TV_D_10000_S;
    when 0_000_078 =>
      The_Tv := TV_D_12800_S;
    when 0_000_062 =>
      The_Tv := TV_D_16000_S;
    when 0_000_050 =>
      The_Tv := TV_D_20000_S;
    when 0_000_039 =>
      The_Tv := TV_D_25600_S;
    when 0_000_031 =>
      The_Tv := TV_D_32000_S;
    when others =>
      if Is_Exact then
        raise Unknown;
      end if;
      The_Item.Mode := Timer_Mode;
      return The_Item;
    end case;
    if Force_Timer then
      The_Item.Mode := Timer_Mode;
    else
      The_Item.T_Value := The_Tv;
      The_Item.Mode := Tv_Mode;
    end if;
    return The_Item;
  exception
  when others =>
    raise Unknown;
  end Value;


  function Values (Images : String) return List is
    Image_List : constant Text.Strings := Text.Strings_Of (Images, Separator => ',');
    The_List   : List(1 .. Image_List.Count);
  begin
    for Index in The_List'range loop
      The_List(Index) := Item'(Value (Image_List(Index)));
    end loop;
    return The_List;
  end Values;


  function Mode (The_Item : Item) return Kind is
  begin
    return The_Item.Mode;
  end Mode;


  function Time_Value (The_Item : Item) return Tv is
  begin
    return The_Item.T_Value;
  end Time_Value;


  function Time (The_Item : Item) return Duration is
  begin
    return The_Item.Time_Value;
  end Time;


  function From_Camera return Item is
  begin
    return (Mode   => From_Camera,
            others => <>);
  end From_Camera;


  function Filename_Part (The_Item : Item) return String is
    S : constant Character := 's'; -- seconds
  begin
    case The_Item.Mode is
    when From_Camera =>
      raise Program_Error;
    when Tv_Mode =>
      declare
        Image : constant String := The_Item.T_Value'image;
      begin
        case The_Item.T_Value is
        when Tv_30_S .. Tv_4_S | Tv_2_S | Tv_1_S =>
          return Image(Image'first + 3 .. Image'last - 2) & S;
        when Tv_3_2_S | Tv_2_5_S | Tv_1_6_S | Tv_1_3_S | Tv_0_8_S .. Tv_0_3_S =>
          return Image(Image'first + 3) & '.' & Image(Image'last - 2) & S;
        when Tv_D_4_S .. TV_D_32000_S =>
          return "1p" & Image(Image'first + 5 .. Image'last - 2) & S;
        end case;
      exception
      when others =>
        raise Program_Error;
      end;
    when Timer_Mode =>
      declare
        Image : constant String := The_Item.Time_Value'image;
      begin
        return Image(Image'first + 1 .. Image'last) & S;
      end;
    end case;
  end Filename_Part;


  procedure Put_Image (S : in out Ada.Strings.Text_Buffers.Root_Buffer_Type'class;
                       V :        Item) is
  begin
    case V.Mode is
    when From_Camera =>
      S.Put ("[]");
    when Tv_Mode =>
      declare
        Image : constant String := V.T_Value'image;
      begin
        case V.T_Value is
        when Tv_30_S .. Tv_4_S | Tv_2_S | Tv_1_S =>
          S.Put (Image(Image'first + 3 .. Image'last - 2));
        when Tv_3_2_S | Tv_2_5_S | Tv_1_6_S | Tv_1_3_S | Tv_0_8_S .. Tv_0_3_S =>
          S.Put ([Image(Image'first + 3), '.', Image(Image'last - 2)]);
        when Tv_D_4_S .. TV_D_32000_S =>
          S.Put ("1/" & Image(Image'first + 5 .. Image'last - 2));
        end case;
      exception
      when others =>
        S.Put (Image);
      end;
    when Timer_Mode =>
      declare
        Image : constant String := V.Time_Value'image;
      begin
        S.Put (Image(Image'first + 1 .. Image'last));
      end;
    end case;
  exception
  when others =>
    S.Put ("???");
  end Put_Image;

end Exposure;
