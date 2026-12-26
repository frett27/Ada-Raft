with Raft; use Raft;
with Raft.Bounded_Log;
with Raft.Log_Core;

--  Log of commands kept by a node. The index and slot logic is the SPARK
--  generic Raft.Bounded_Log, the Raft log rules the SPARK generic
--  Raft.Log_Core; this package instantiates both with command pointers and turns its preconditions into exceptions.
package Raft.Log_Storage is

   --  Fixed-size physical log; logical indices may grow without bound as long
   --  as compaction keeps the retained suffix within this capacity.
   MAX_PHYSICAL_INDEX : constant TransactionLogIndex_Type := 100;

   Default_Entry : constant Command_And_Term_Entry_Type := (C => null, T => 0);

   package Command_Log is new Raft.Bounded_Log
     (Element_Type => Command_And_Term_Entry_Type,
      Default      => Default_Entry,
      Capacity     => Positive (MAX_PHYSICAL_INDEX));

   function Term_Of (E : Command_And_Term_Entry_Type) return Term_Type is
     (E.T);

   package Core is new Raft.Log_Core
     (Element_Type => Command_And_Term_Entry_Type,
      Batch        => TLog_Type,
      Term_Of      => Term_Of,
      Logs         => Command_Log);

   subtype Shifted_Log is Command_Log.Log_Type;

   Log_Full : exception;

   procedure Clear (L : out Shifted_Log) renames Command_Log.Clear;

   function Base_Index (L : Shifted_Log) return TransactionLogIndex_Type is
     (L.Base);

   function Upper_Bound (L : Shifted_Log) return TransactionLogIndex_Type is
     (L.Upper);

   function Is_Empty (L : Shifted_Log) return Boolean
     renames Command_Log.Is_Empty;

   function Is_Full (L : Shifted_Log) return Boolean is
     (not Command_Log.Fits (L, L.Upper));

   function Retained_Entry_Count (L : Shifted_Log) return Natural;

   function Contains
     (L : Shifted_Log; Logical : TransactionLogIndex_Type) return Boolean
     renames Command_Log.Contains;

   function Get
     (L       : Shifted_Log;
      Logical : TransactionLogIndex_Type) return Command_And_Term_Entry_Type
     renames Command_Log.Get;

   --  Raises Constraint_Error below the base, Log_Full beyond capacity.
   procedure Put
     (L         : in out Shifted_Log;
      Logical   : TransactionLogIndex_Type;
      Log_Entry : Command_And_Term_Entry_Type);

   --  Raises Log_Full when every physical slot is used.
   function Append
     (L         : in out Shifted_Log;
      Log_Entry : Command_And_Term_Entry_Type)
     return TransactionLogIndex_Type;

   --  Test support: forces the bound without storing entries.
   procedure Set_Upper_Bound
     (L     : in out Shifted_Log;
      Upper : TransactionLogIndex_Type);

   --  Raises Constraint_Error when Last_Included is before the base.
   procedure Compact_Prefix
     (L             : in out Shifted_Log;
      Last_Included : TransactionLogIndex_Type);

   procedure Reset_After_Snapshot
     (L             : out Shifted_Log;
      Last_Included : TransactionLogIndex_Type)
     renames Command_Log.Reset_After_Snapshot;

end Raft.Log_Storage;
