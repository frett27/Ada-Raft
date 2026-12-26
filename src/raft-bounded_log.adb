package body Raft.Bounded_Log with SPARK_Mode => On is

   procedure Clear (L : out Log_Type) is
   begin
      L := (Base  => Index'First,
            Upper => Index'First,
            Slots => (others => Default));
   end Clear;

   procedure Put (L : in out Log_Type; Logical : Index; Item : Element_Type)
   is
   begin
      L.Slots (Natural (Logical) - Natural (L.Base) + 1) := Item;

      if Logical >= L.Upper then
         L.Upper := Logical + 1;
      end if;
   end Put;

   procedure Append
     (L : in out Log_Type; Item : Element_Type; New_Index : out Index)
   is
   begin
      New_Index := L.Upper;
      Put (L, New_Index, Item);
   end Append;

   procedure Truncate (L : in out Log_Type; Logical : Index) is
   begin
      L.Upper := Logical;
   end Truncate;

   procedure Compact_Prefix (L : in out Log_Type; Last_Included : Index) is
      New_Base  : constant Index := Last_Included + 1;
      New_Slots : Slot_Array     := (others => Default);
      Shift     : Natural;
   begin
      if L.Upper <= New_Base then
         Reset_After_Snapshot (L, Last_Included);
         return;
      end if;

      Shift := Natural (New_Base) - Natural (L.Base);

      for S in 1 .. Natural (L.Upper) - Natural (New_Base) loop
         New_Slots (S) := L.Slots (S + Shift);

         pragma Loop_Invariant
           (for all K in 1 .. S => New_Slots (K) = L.Slots (K + Shift));
      end loop;

      L.Slots := New_Slots;
      L.Base  := New_Base;
   end Compact_Prefix;

   procedure Reset_After_Snapshot (L : out Log_Type; Last_Included : Index)
   is
   begin
      L := (Base  => Last_Included + 1,
            Upper => Last_Included + 1,
            Slots => (others => Default));
   end Reset_After_Snapshot;

end Raft.Bounded_Log;
