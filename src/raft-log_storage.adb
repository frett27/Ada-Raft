package body Raft.Log_Storage is

   function Retained_Entry_Count (L : Shifted_Log) return Natural is
     (if Is_Empty (L) then 0 else Command_Log.Count (L));

   procedure Put
     (L         : in out Shifted_Log;
      Logical   : TransactionLogIndex_Type;
      Log_Entry : Command_And_Term_Entry_Type)
   is
   begin
      if Logical < L.Base then
         raise Constraint_Error with
           "logical log index below storage base";
      end if;

      if not Command_Log.Fits (L, Logical) then
         raise Log_Full;
      end if;

      Command_Log.Put (L, Logical, Log_Entry);
   end Put;

   function Append
     (L         : in out Shifted_Log;
      Log_Entry : Command_And_Term_Entry_Type)
     return TransactionLogIndex_Type
   is
      New_Index : TransactionLogIndex_Type;
   begin
      if not Command_Log.Fits (L, L.Upper) then
         raise Log_Full;
      end if;

      Command_Log.Append (L, Log_Entry, New_Index);
      return New_Index;
   end Append;

   procedure Set_Upper_Bound
     (L     : in out Shifted_Log;
      Upper : TransactionLogIndex_Type)
   is
   begin
      L.Upper := Upper;
   end Set_Upper_Bound;

   procedure Compact_Prefix
     (L             : in out Shifted_Log;
      Last_Included : TransactionLogIndex_Type)
   is
   begin
      if Natural (Last_Included) + 1 < Natural (L.Base) then
         raise Constraint_Error with
           "compaction index below storage base";
      end if;

      Command_Log.Compact_Prefix (L, Last_Included);
   end Compact_Prefix;

end Raft.Log_Storage;
