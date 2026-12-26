--  Bounded log with logical indices: the retained suffix Base .. Upper - 1 of
--  an unbounded log, stored in Capacity physical slots.
--
--  The algorithm never looks inside an element, so it is generic: the runtime
--  instance (Raft.Log_Storage) stores command pointers, which SPARK cannot
--  copy; the proof instance (Raft.Log_Proof) stores terms.
generic
   type Element_Type is private;
   Default  : Element_Type;
   Capacity : Positive;
package Raft.Bounded_Log with SPARK_Mode => On is

   subtype Index is TransactionLogIndex_Type;
   subtype Slot_Index is Positive range 1 .. Capacity;

   type Slot_Array is array (Slot_Index) of Element_Type;

   --  Upper is exclusive (next free logical index).
   type Log_Type is record
      Base  : Index      := Index'First;
      Upper : Index      := Index'First;
      Slots : Slot_Array := (others => Default);
   end record;

   function Is_Valid (L : Log_Type) return Boolean is
     (L.Upper >= L.Base
      and then Natural (L.Upper) - Natural (L.Base) <= Capacity)
     with Global => null;

   function Is_Empty (L : Log_Type) return Boolean is (L.Upper <= L.Base)
     with Global => null;

   function Count (L : Log_Type) return Natural is
     (Natural (L.Upper) - Natural (L.Base))
     with Global => null,
          Pre    => Is_Valid (L);

   function Contains (L : Log_Type; Logical : Index) return Boolean is
     (Logical >= L.Base and then Logical < L.Upper)
     with Global => null;

   --  Logical has a physical slot (whether or not it is occupied).
   function Fits (L : Log_Type; Logical : Index) return Boolean is
     (Logical >= L.Base
      and then Natural (Logical) - Natural (L.Base) < Capacity)
     with Global => null;

   function Get (L : Log_Type; Logical : Index) return Element_Type is
     (if Contains (L, Logical)
      then L.Slots (Natural (Logical) - Natural (L.Base) + 1)
      else Default)
     with Global => null,
          Pre    => Is_Valid (L);

   procedure Clear (L : out Log_Type)
     with Global => null,
          Post =>
            Is_Valid (L) and then Is_Empty (L) and then L.Base = Index'First;

   --  Store one element; every other retained element is unchanged.
   procedure Put (L : in out Log_Type; Logical : Index; Item : Element_Type)
     with Global => null,
          Pre  =>
            Is_Valid (L)
            and then Fits (L, Logical)
            and then Logical < Index'Last,
          Post =>
            Is_Valid (L)
            and then L.Base = L.Base'Old
            and then L.Upper = Index'Max (L.Upper'Old, Logical + 1)
            and then Get (L, Logical) = Item
            and then
              (for all I in Index =>
                 (if Contains (L'Old, I) and then I /= Logical
                  then Get (L, I) = Get (L'Old, I)));

   procedure Append
     (L : in out Log_Type; Item : Element_Type; New_Index : out Index)
     with Global => null,
          Pre  =>
            Is_Valid (L)
            and then Count (L) < Capacity
            and then L.Upper < Index'Last,
          Post =>
            Is_Valid (L)
            and then New_Index = L.Upper'Old
            and then L.Base = L.Base'Old
            and then L.Upper = New_Index + 1
            and then Get (L, New_Index) = Item
            and then
              (for all I in Index =>
                 (if Contains (L'Old, I) then Get (L, I) = Get (L'Old, I)));

   --  Drop Logical and everything after it.
   procedure Truncate (L : in out Log_Type; Logical : Index)
     with Global => null,
          Pre  => Is_Valid (L) and then Logical in L.Base .. L.Upper,
          Post =>
            Is_Valid (L)
            and then L.Base = L.Base'Old
            and then L.Upper = Logical
            and then
              (for all I in Index =>
                 (if I < Logical then Get (L, I) = Get (L'Old, I)));

   --  Drop everything up to and including Last_Included; nothing after it is
   --  lost or altered.
   procedure Compact_Prefix (L : in out Log_Type; Last_Included : Index)
     with Global => null,
          Pre  =>
            Is_Valid (L)
            and then Last_Included < Index'Last
            and then Last_Included + 1 >= L.Base,
          Post =>
            Is_Valid (L)
            and then L.Base = Last_Included + 1
            and then L.Upper = Index'Max (L.Upper'Old, Last_Included + 1)
            and then
              (for all I in Index =>
                 (if I > Last_Included and then Contains (L'Old, I)
                  then
                    Contains (L, I) and then Get (L, I) = Get (L'Old, I)));

   procedure Reset_After_Snapshot (L : out Log_Type; Last_Included : Index)
     with Global => null,
          Pre  => Last_Included < Index'Last,
          Post =>
            Is_Valid (L)
            and then Is_Empty (L)
            and then L.Base = Last_Included + 1;

end Raft.Bounded_Log;
