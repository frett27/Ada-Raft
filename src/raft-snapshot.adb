with Raft; use Raft;

with Raft.Node; use Raft.Node;
with Raft.Log_Storage; use Raft.Log_Storage;
with Raft.Snapshot_Transfer; use Raft.Snapshot_Transfer;
with Raft.State_Machine; use Raft.State_Machine;

package body Raft.Snapshot is

   procedure Set_Compact_Threshold (Value : Natural) is
   begin
      COMPACT_THRESHOLD := Value;
   end Set_Compact_Threshold;

   function Get_Compact_Threshold return Natural is
   begin
      return COMPACT_THRESHOLD;
   end Get_Compact_Threshold;

   procedure Set_Compact_Log_Retention (Value : Natural) is
   begin
      COMPACT_LOG_RETENTION := Value;
   end Set_Compact_Log_Retention;

   function Get_Compact_Log_Retention return Natural is
   begin
      return COMPACT_LOG_RETENTION;
   end Get_Compact_Log_Retention;

   function Mark
     (NS : Raft.Node.Raft_Node_State) return Raft.Rules.Snapshot_Mark is
   begin
      return
        (Exists => NS.Has_Snapshot,
         Index  => NS.Snapshot_Last_Included_Index,
         Term   => NS.Snapshot_Last_Included_Term);
   end Mark;

   procedure Set_Mark
     (NS : in out Raft.Node.Raft_Node_State; S : Raft.Rules.Snapshot_Mark) is
   begin
      NS.Has_Snapshot                 := S.Exists;
      NS.Snapshot_Last_Included_Index := S.Index;
      NS.Snapshot_Last_Included_Term  := S.Term;
   end Set_Mark;

   function First_Retained_Log_Index
     (NS : Raft.Node.Raft_Node_State) return TransactionLogIndex_Type is
   begin
      return Raft.Rules.Upper (Mark (NS));
   end First_Retained_Log_Index;

   function Last_Log_Index
     (NS : Raft.Node.Raft_Node_State) return TransactionLogIndex_Type is
   begin
      return
        (if Upper_Bound (NS.Log) = 1 then 1 else Upper_Bound (NS.Log) - 1);
   end Last_Log_Index;

   function Has_Log_Entry_At
     (NS    : Raft.Node.Raft_Node_State;
      Index : TransactionLogIndex_Type) return Boolean
   is
      First_Retained : constant TransactionLogIndex_Type :=
        First_Retained_Log_Index (NS);
   begin
      if NS.Has_Snapshot and then Index = NS.Snapshot_Last_Included_Index then
         return True;
      end if;

      if Index >= First_Retained
        and then Index < Upper_Bound (NS.Log)
      then
         return True;
      end if;

      return False;
   end Has_Log_Entry_At;

   function Log_Term_At
     (NS    : Raft.Node.Raft_Node_State;
      Index : TransactionLogIndex_Type) return Term_Type
   is
   begin
      if NS.Has_Snapshot and then Index = NS.Snapshot_Last_Included_Index then
         return NS.Snapshot_Last_Included_Term;
      end if;

      return Get (NS.Log, Index).T;
   end Log_Term_At;

   function Log_Entry_At
     (NS    : Raft.Node.Raft_Node_State;
      Index : TransactionLogIndex_Type) return Command_And_Term_Entry_Type
   is
   begin
      if NS.Has_Snapshot and then Index = NS.Snapshot_Last_Included_Index then
         return (C => null, T => NS.Snapshot_Last_Included_Term);
      end if;

      return Get (NS.Log, Index);
   end Log_Entry_At;

   function Follower_Needs_Snapshot
     (Leader_NS  : Raft.Node.Raft_Node_State;
      Next_Index : TransactionLogIndex_Type) return Boolean is
   begin
      return
        Core.Plan_Send
          (Leader_NS.Log, Mark (Leader_NS), Next_Index, Max_Count => 1)
          .Use_Snapshot;
   end Follower_Needs_Snapshot;

   procedure Compact_If_Needed (MState : RaftNodeStruct_Access)
   is
      NS         : Raft_Node_State renames MState.Node_State;
      S          : Raft.Rules.Snapshot_Mark := Mark (NS);
      Data       : Snapshot_Blob := (others => 0);
      App_Length : Snapshot_Length := 0;
   begin
      if not Core.Should_Compact
        (NS.Log, S, MState.Last_Applied_Strict, COMPACT_THRESHOLD)
      then
         return;
      end if;

      --  The application state reflects exactly the applied entries. Saved
      --  first: if it fails, the log is still whole.
      if MState.Application_State /= null then
         Save_Snapshot
           (MState.Application_State.all, Data, HEADER_BYTES + 1, App_Length);
      end if;

      Core.Compact
        (NS.Log, S, MState.Last_Applied_Strict, COMPACT_LOG_RETENTION);
      Write_Header (Data, S.Index, S.Term);

      Set_Mark (NS, S);
      NS.Snapshot_Data        := Data;
      NS.Snapshot_Data_Length := HEADER_BYTES + App_Length;
   end Compact_If_Needed;

   procedure Apply_Install_Snapshot
     (MState              : RaftNodeStruct_Access;
      Last_Included_Index : TransactionLogIndex_Type;
      Last_Included_Term  : Term_Type;
      Data                : Snapshot_Blob;
      Data_Length         : Snapshot_Length)
   is
      NS        : Raft_Node_State renames MState.Node_State;
      S         : Raft.Rules.Snapshot_Mark := Mark (NS);
      Installed : Boolean;
   begin
      if not Has_Header
        (Data, Data_Length, Last_Included_Index, Last_Included_Term)
      then
         return;
      end if;

      Core.Install_Snapshot
        (NS.Log, S, MState.Commit_Index_Strict,
         Last_Included_Index, Last_Included_Term, COMPACT_LOG_RETENTION,
         Installed);
      if not Installed then
         return;
      end if;

      Set_Mark (NS, S);
      NS.Snapshot_Data           := Data;
      NS.Snapshot_Data_Length    := Data_Length;
      MState.Last_Applied_Strict := MState.Commit_Index_Strict;

      if MState.Application_State /= null
        and then Data_Length > HEADER_BYTES
      then
         Restore_Snapshot
           (MState.Application_State.all, Data, HEADER_BYTES + 1,
            Data_Length - HEADER_BYTES);
      end if;
   end Apply_Install_Snapshot;

end Raft.Snapshot;
