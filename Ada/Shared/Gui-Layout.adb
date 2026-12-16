package body Gui.Layout is

  function Group_Element (Arrangement   : Direction;
                          Gap           : Natural := 0;
                          Margin        : Natural := 0;
                          Weight        : Natural := 1;
                          Equal_Cells   : Boolean := False;
                          Aspects_Ratio : Float := 0.0;
                          Minimum_Width : Natural := 0;
                          Top_Margin    : Integer := -1) return Element is
  begin
    if Aspects_Ratio < 0.0 then
      raise Constraint_Error;
    end if;
    return new Node'(Is_Group     => True,
                     Arrangement  => Arrangement,
                     Gap          => Gap,
                     Margin       => Margin,
                     Top_Margin   => (if Top_Margin < 0 then Margin else Natural (Top_Margin)),
                     Weight       => Weight,
                     Equal_Cells  => Equal_Cells,
                     Aspect_Ratio => Aspects_Ratio,
                     Required     => (Width => Minimum_Width, Height => 0),
                     others       => <>);
  end Group_Element;


  function Control (Min    : Size;
                    Weight : Natural := 0) return Element is
  begin
    return new Node'(Required => Min, Weight => Weight, others => <>);
  end Control;


  procedure Append (Parent        : Element;
                    Child_Element : Element) is
    Ancestor : Element := Parent;
  begin
    if not Parent.Is_Group or else Child_Element.Parent /= null then
      raise Program_Error;
    end if;
    while Ancestor /= null loop
      if Ancestor = Child_Element then
        raise Program_Error;
      end if;
      Ancestor := Ancestor.Parent;
    end loop;
    Child_Element.Parent := Parent;
    if Parent.Last = null then
      Parent.First := Child_Element;
    else
      Parent.Last.Next := Child_Element;
    end if;
    Parent.Last := Child_Element;
  end Append;


  procedure Set_Enabled (Item : Element; Enabled : Boolean) is
  begin
    Item.Enabled := Enabled;
  end Set_Enabled;


  function Is_Enabled (Item : Element) return Boolean is
    Ancestor : Element := Item;
  begin
    while Ancestor /= null loop
      if not Ancestor.Enabled then
        return False;
      end if;
      Ancestor := Ancestor.Parent;
    end loop;
    return True;
  end Is_Enabled;


  procedure Set_Hidden (Item : Element; Hidden : Boolean) is
  begin
    Item.Hidden := Hidden;
  end Set_Hidden;


  function Is_Hidden (Item : Element) return Boolean is
    Ancestor : Element := Item;
  begin
    while Ancestor /= null loop
      if Ancestor.Hidden then
        return True;
      end if;
      Ancestor := Ancestor.Parent;
    end loop;
    return False;
  end Is_Hidden;


  function Visible_From (Item : Element) return Element is
    Result : Element := Item;
  begin
    while Result /= null and then Result.Hidden loop
      Result := Result.Next;
    end loop;
    return Result;
  end Visible_From;


  procedure Align_Title (Row : Element) is
  begin
    if not Row.Is_Group or else Row.Arrangement /= Horizontal or else Row.First = null then
      raise Program_Error;
    end if;
    Row.Has_Title := True;
  end Align_Title;


  function Title_Width (Item : Element) return Natural is
    Row   : constant Element := Item.Parent;
    Peer  : Element;
    Width : Natural := Item.Required.Width;
  begin
    if Row /= null and then Row.Has_Title and then Row.First = Item and then
      Row.Parent /= null and then Row.Parent.Arrangement = Vertical
    then
      Peer := Row.Parent.First;
      while Peer /= null loop
        if not Peer.Hidden and then Peer.Has_Title then
          Width := Natural'max (Width, Peer.First.Required.Width);
        end if;
        Peer := Peer.Next;
      end loop;
    end if;
    return Width;
  end Title_Width;


  function Along (Item        : Size;
                  Arrangement : Direction) return Natural is
  begin
    if Arrangement = Horizontal then
      return Item.Width;
    else
      return Item.Height;
    end if;
  end Along;


  function Across (Item        : Size;
                   Arrangement : Direction) return Natural is
  begin
    if Arrangement = Horizontal then
      return Item.Height;
    else
      return Item.Width;
    end if;
  end Across;


  function Margins (Item : Element) return Size is
  begin
    return (Width  => 2 * Item.Margin,
            Height => Item.Top_Margin + Item.Margin);
  end Margins;


  function Scaled_Extent (Item : Element; Other : Natural; Axis : Direction) return Float is
    Outer    : constant Size := Margins (Item);
    Interior : constant Float := Float (Other - Across (Outer, Axis));
  begin
    if Axis = Horizontal then
      return Interior * Item.Aspect_Ratio;
    else
      return Interior / Item.Aspect_Ratio;
    end if;
  end Scaled_Extent;


  function Minimum (Item : Element) return Size is
    Outer         : constant Size := Margins (Item);
    Child_Element : Element := Visible_From (Item.First);
    Count         : Natural := 0;
    Total         : Natural := 0;
    Largest       : Natural := 0;
    Cross         : Natural := 0;
    Required      : Size;

    function Required_Size (Extent : Natural;
                            Other  : Natural;
                            Axis   : Direction) return Natural is
      Scaled : constant Float := Scaled_Extent (Item, Other, Axis);
    begin
      return Natural'max (Extent, Along (Outer, Axis) + Natural (Float'ceiling (Scaled)));
    end Required_Size;

  begin -- Minimum
    if not Item.Is_Group then
      return (Width  => Title_Width (Item),
              Height => Item.Required.Height);
    end if;
    while Child_Element /= null loop
      Required := Minimum (Child_Element);
      Count := Count + 1;
      Total := Total + Along (Required, Item.Arrangement);
      Largest := Natural'max (Largest, Along (Required, Item.Arrangement));
      Cross := Natural'max (Cross, Across (Required, Item.Arrangement));
      Child_Element := Visible_From (Child_Element.Next);
    end loop;
    if Item.Equal_Cells then
      Total := Count * Largest;
    end if;
    Total := Total + Along (Outer, Item.Arrangement);
    Cross := Cross + Across (Outer, Item.Arrangement);
    if Count > 0 then
      Total := Total + (Count - 1) * Item.Gap;
    end if;
    if Item.Arrangement = Horizontal then
      Required := (Width => Total, Height => Cross);
    else
      Required := (Width => Cross, Height => Total);
    end if;
    Required.Width := Natural'max (Required.Width, Item.Required.Width);
    if Item.Aspect_Ratio > 0.0 then
      Required.Width := Required_Size (Required.Width, Required.Height, Axis => Horizontal);
      Required.Height := Required_Size (Required.Height, Required.Width, Axis => Vertical);
    end if;
    return Required;
  end Minimum;


  procedure Arrange (Item : Element; Area : Rectangle) is

    Required      : constant Size := Minimum (Item);
    Outer         : constant Size := Margins (Item);
    Child_Element : Element := Visible_From (Item.First);
    Count         : Natural := 0;
    Total_Weight  : Natural := 0;
    Largest       : Natural := 0;
    Total         : Natural := 0;
    Extra         : Natural;
    Share         : Natural;
    Extent        : Natural;
    Cross         : Natural;
    Offset        : Natural;
    Used_Weight   : Natural := 0;
    Distributed   : Natural := 0;
    Available     : Natural;
    Child_Area    : Rectangle;
    Child_Size    : Size;
    Fit           : Rectangle := Area;
    Reserved      : Natural := 0;
    Limit         : Natural;
    Bonus         : Natural;

    function Fitted_Size (The_Element : Element; Other : Natural; Axis : Direction) return Natural is
      Scaled : constant Float := Scaled_Extent (The_Element, Other, Axis);
    begin
      return Along (Margins (The_Element), Axis) + Natural(Float'floor(Scaled));
    end Fitted_Size;


    function Capacity (The_Child  : Element;
                       Cross_Size : Natural) return Natural is
      Base   : constant Natural := Along (Minimum (The_Child), Item.Arrangement);
      Target : Natural;
      Member : Element;
      Result : Natural := 0;
    begin
      if The_Child.Aspect_Ratio > 0.0 then
        Target := Fitted_Size (The_Child, Cross_Size, Axis => Item.Arrangement);
        return Natural'max (Base, Target) - Base;
      elsif The_Child.Is_Group and then The_Child.Weight = 0 and then
        The_Child.Arrangement = Item.Arrangement and then not The_Child.Equal_Cells
      then
        -- A fixed group may need extra space to fit its aspect-constrained children.
        Member := Visible_From (The_Child.First);
        while Member /= null loop
          Result := Result + Capacity (Member, Cross_Size - Across (Margins (The_Child), Item.Arrangement));
          Member := Visible_From (Member.Next);
        end loop;
      end if;
      return Result;
    end Capacity;

  begin -- Arrange
    if Area.Width < Required.Width or else Area.Height < Required.Height then
      raise Constraint_Error with "layout below minimum size";
    end if;
    if Item.Aspect_Ratio > 0.0 then
      if Float (Area.Width - Outer.Width) > Float (Area.Height - Outer.Height) * Item.Aspect_Ratio then
        Fit.Width := Natural'max (Required.Width, Fitted_Size (Item, Area.Height, Axis => Horizontal));
        Fit.X := Area.X + (Area.Width - Fit.Width) / 2;
      else
        Fit.Height := Natural'max (Required.Height, Fitted_Size (Item, Area.Width, Axis => Vertical));
      end if;
    end if;
    Item.Area := Fit;
    if not Item.Is_Group then
      return;
    end if;
    Available := Along ((Width => Fit.Width, Height => Fit.Height), Item.Arrangement);
    Cross := Across ((Width => Fit.Width, Height => Fit.Height), Item.Arrangement) - Across (Outer, Item.Arrangement);
    Offset := (if Item.Arrangement = Horizontal then Item.Margin else Item.Top_Margin);
    while Child_Element /= null loop
      Count := Count + 1;
      Child_Size := Minimum (Child_Element);
      Total := Total + Along (Child_Size, Item.Arrangement);
      Largest := Natural'max (Largest, Along (Child_Size, Item.Arrangement));
      Child_Element := Visible_From (Child_Element.Next);
    end loop;
    if Item.Equal_Cells then
      Total := Count * Largest;
      Total_Weight := Count;
    end if;
    Total := Total + Along (Outer, Item.Arrangement);
    if Count > 0 then
      Total := Total + (Count - 1) * Item.Gap;
    end if;
    Extra := Available - Total;
    if not Item.Equal_Cells then
      Child_Element := Visible_From (Item.First);
      while Child_Element /= null loop
        if Child_Element.Aspect_Ratio > 0.0 or else Child_Element.Weight = 0 then
          Reserved := Reserved + Natural'min (Extra - Reserved, Capacity (Child_Element, Cross));
        else
          Total_Weight := Total_Weight + Child_Element.Weight;
        end if;
        Child_Element := Visible_From (Child_Element.Next);
      end loop;
    end if;
    Extra := Extra - Reserved;
    Limit := Reserved;
    Child_Element := Visible_From (Item.First);
    while Child_Element /= null loop
      if Item.Equal_Cells then
        Extent := Largest;
        Used_Weight := Used_Weight + 1;
      else
        Extent := Along (Minimum (Child_Element), Item.Arrangement);
        if Child_Element.Aspect_Ratio > 0.0 or else Child_Element.Weight = 0 then
          Bonus := Natural'min (Limit, Capacity (Child_Element, Cross));
          Limit := Limit - Bonus;
          Extent := Extent + Bonus;
        else
          Used_Weight := Used_Weight + Child_Element.Weight;
        end if;
      end if;
      if Total_Weight > 0 then
        Share := Natural (Value(Extra) * Value(Used_Weight) / Value(Total_Weight));
        Extent := Extent + Share - Distributed;
        Distributed := Share;
      end if;
      if Item.Arrangement = Horizontal then
        Child_Area := (X      => Fit.X + Offset,
                       Y      => Fit.Y + Item.Top_Margin,
                       Width  => Extent,
                       Height => Cross);
      else
        Child_Area := (X      => Fit.X + Item.Margin,
                       Y      => Fit.Y + Offset,
                       Width  => Cross,
                       Height => Extent);
      end if;
      Arrange (Child_Element, Child_Area);
      Child_Element := Visible_From (Child_Element.Next);
      if Child_Element /= null then
        Offset := Offset + Extent + Item.Gap;
      end if;
    end loop;
  end Arrange;


  function Bounds (Item : Element) return Rectangle is
  begin
    return Item.Area;
  end Bounds;

end Gui.Layout;
