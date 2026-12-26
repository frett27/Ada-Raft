with AUnit.Test_Cases; use AUnit.Test_Cases;
with AUnit.Assertions; use AUnit.Assertions;
with TestRaftSystem;
with Test_Banners;
with Test_Raft;
with Raft;              use Raft;
with Raft.Snapshot;     use Raft.Snapshot;
with Raft.Log_Storage; use Raft.Log_Storage;
with Raft.Node;           use Raft.Node;

package body Test_Raft_Compaction is

   Suite_Name : constant String := "Raft Compaction Tests";

   procedure Banner (Test_Name : String) is
   begin
      Test_Banners.Begin_Test (Suite_Name, Test_Name);
   end Banner;

   procedure No_Debug (Message : String) is null;

   package RS is new TestRaftSystem
     (SERVER_NUMBER      => 3,
      Debug_Test_Message => No_Debug'Access);

   procedure Register_Tests (T : in out Raft_Compaction_Tests) is
      use AUnit.Test_Cases.Registration;
   begin
      Register_Routine
        (T,
         Test_Local_Compaction_After_Commit'Access,
         "Local compaction after commit");
      Register_Routine
        (T,
         Test_Lagging_Follower_Install_Snapshot'Access,
         "Lagging follower install snapshot");
      Register_Routine
        (T,
         Test_Log_Retention_After_Compact'Access,
         "Log retention after compact");
      Register_Routine
        (T,
         Test_Compact_With_Commands_In_Flight'Access,
         "Compact with commands in flight");
   end Register_Tests;

   function Name (T : Raft_Compaction_Tests) return Message_String is
   begin
      return Format ("Raft Compaction Tests");
   end Name;

   function Make_Command (Value : Integer) return Command_Type is
   begin
      return new Test_Raft.Test_Command'(Value => Value);
   end Make_Command;

   type App_State_Array is
     array (1 .. RS.SYSTEM_SERVER_NUMBER) of aliased Test_Raft.Test_Application_State;

   App_States : App_State_Array;

   procedure Attach_Application_States is
   begin
      for SID in 1 .. RS.SYSTEM_SERVER_NUMBER loop
         RS.Get_Node (SID).State.Application_State :=
           App_States (SID)'Access;
      end loop;
   end Attach_Application_States;

   function Cluster_Commit_In_Sync
     (Min_Leader_Commit : TransactionLogIndex_Type) return Boolean
   is
      Current_Leader : constant ServerID_Type := RS.Leader_Id;
      Ref_Commit     : TransactionLogIndex_Type;
   begin
      if Current_Leader = NULL_SERVER then
         return False;
      end if;

      Ref_Commit := RS.Node_Commit_Index (Current_Leader);

      if Ref_Commit < Min_Leader_Commit then
         return False;
      end if;

      for SID in 1 .. RS.SYSTEM_SERVER_NUMBER loop
         if RS.Node_Commit_Index (SID) /= Ref_Commit then
            return False;
         end if;
      end loop;

      return True;
   end Cluster_Commit_In_Sync;

   procedure Run_Until_Commit
     (Target : TransactionLogIndex_Type; Max_Epochs : Natural)
   is
   begin
      for Round in 1 .. 8_000 loop
         RS.Process_Pending_Messages;

         if Cluster_Commit_In_Sync (Target) then
            return;
         end if;
      end loop;

      for E in 1 .. Max_Epochs loop
         RS.Advance_One_Epoch (RS.Epoch_Type (E));
         RS.Process_Pending_Messages;

         if Cluster_Commit_In_Sync (Target) then
            return;
         end if;
      end loop;
   end Run_Until_Commit;

   procedure Test_Local_Compaction_After_Commit
     (T : in out Test_Cases.Test_Case'Class)
   is
      Leader : ServerID_Type;
   begin
      Set_Compact_Threshold (15);
      Banner ("Local compaction after commit");
      RS.Initialize_System;
      Attach_Application_States;

      Leader := RS.Elect_Leader (1, 50);
      Assert (Leader /= NULL_SERVER, "leader should be elected");

      for I in 1 .. 18 loop
         RS.Send_Client_Command (Leader, Make_Command (Integer (I)));
         RS.Run_Steps (15);
      end loop;

      Run_Until_Commit (18, 250);

      Assert
        (RS.Node_Has_Snapshot (Leader),
         "leader should compact log after commit threshold");
      Assert
        (RS.Node_Snapshot_Last_Index (Leader) >=
           TransactionLogIndex_Type (Get_Compact_Threshold),
         "snapshot should include compacted prefix");
      Assert
        (RS.Node_First_Retained_Log_Index (Leader) >
           RS.Node_Snapshot_Last_Index (Leader),
         "retained log should start after snapshot");

      declare
         Sum1 : constant Integer :=
           Test_Raft.Application_Sum
             (RS.Get_Node (1).State.Application_State);
         Sum2 : constant Integer :=
           Test_Raft.Application_Sum
             (RS.Get_Node (2).State.Application_State);
         Sum3 : constant Integer :=
           Test_Raft.Application_Sum
             (RS.Get_Node (3).State.Application_State);
      begin
         Assert (Sum1 > 0, "application state should reflect applied commands");
         Assert (Sum2 > 0 and Sum3 > 0, "followers should apply committed commands");
      end;
   end Test_Local_Compaction_After_Commit;

   procedure Test_Lagging_Follower_Install_Snapshot
     (T : in out Test_Cases.Test_Case'Class)
   is
      Leader : ServerID_Type;
      Ref_Last : TransactionLogIndex_Type;
   begin
      Set_Compact_Threshold (15);
      Banner ("Lagging follower install snapshot");
      RS.Initialize_System;
      Attach_Application_States;

      Leader := RS.Elect_Leader (1, 50);
      Assert (Leader /= NULL_SERVER, "leader should be elected");

      for I in 1 .. 18 loop
         RS.Send_Client_Command (Leader, Make_Command (Integer (I)));
         RS.Run_Steps (15);
      end loop;

      Run_Until_Commit (18, 800);

      Leader := RS.Leader_Id;
      Assert (Leader /= NULL_SERVER, "leader required before partition");

      for SID in 1 .. RS.SYSTEM_SERVER_NUMBER loop
         Assert
           (RS.Node_Commit_Index (SID) = RS.Node_Commit_Index (Leader),
            "pre-partition: node " & ServerID_Type'Image (SID) & " commit in sync");
      end loop;

      RS.Disconnect_Node (3);

      for I in 19 .. 25 loop
         RS.Send_Client_Command (Leader, Make_Command (Integer (I)));
         RS.Run_Steps (15);
      end loop;

      Run_Until_Commit (25, 200);

      Assert
        (RS.Node_Has_Snapshot (Leader),
         "leader should have compacted while follower was offline");

      RS.Connect_Node (3);
      RS.Connect_All_Nodes;

      for I in 1 .. 50 loop
         RS.Process_Pending_Messages;
      end loop;

      RS.TimeOut_SID_Election_Timer (1);
      Leader := RS.Elect_Leader (1, 80);
      Assert (Leader /= NULL_SERVER, "leader should be re-elected after reconnect");

      Run_Until_Commit (25, 800);

      for SID in 1 .. RS.SYSTEM_SERVER_NUMBER loop
         Apply_Committed_Entries (RS.Get_Node (SID).State'Access);
      end loop;

      Ref_Last := RS.Node_Last_Log_Index (Leader);

      Assert
        (RS.Node_Commit_Index (3) >= 18,
         "reconnected follower should retain or advance commit");
      Assert
        (RS.Node_Last_Log_Index (3) >= 18,
         "reconnected follower log should advance from stale prefix");
      Assert
        (RS.Node_Has_Snapshot (3) or else RS.Node_Last_Log_Index (3) = Ref_Last,
         "follower should install snapshot or fully catch up on log");

      declare
         Node3_Sum : constant Integer :=
           Test_Raft.Application_Sum
             (RS.Get_Node (3).State.Application_State);
         Ref_Sum : constant Integer :=
           Test_Raft.Application_Sum
             (RS.Get_Node (2).State.Application_State);
      begin
         Assert (Ref_Sum > 153, "connected follower should apply post-partition commands");
         Assert
           (RS.Get_Node (3).State.Node_State.Snapshot_Data_Length >
              Snapshot_Length (8),
            "follower snapshot should carry application state");
         Assert
           (Node3_Sum > 153,
            "reconnected follower should restore and apply application state");
         Assert
           (Node3_Sum >= Ref_Sum - 30,
            "follower state should be close to cluster after snapshot install");
      end;
   end Test_Lagging_Follower_Install_Snapshot;

   procedure Test_Log_Retention_After_Compact
     (T : in out Test_Cases.Test_Case'Class)
   is
      Leader   : ServerID_Type;
      Snapshot : TransactionLogIndex_Type;
      First_Ix : TransactionLogIndex_Type;
   begin
      Set_Compact_Threshold (5);
      Set_Compact_Log_Retention (5);
      Banner ("Log retention after compact");
      RS.Initialize_System;
      Attach_Application_States;

      Leader := RS.Elect_Leader (1, 50);
      Assert (Leader /= NULL_SERVER, "leader should be elected");

      for I in 1 .. 25 loop
         RS.Send_Client_Command (Leader, Make_Command (Integer (I)));
         RS.Run_Steps (40);
      end loop;

      Run_Until_Commit (26, 400);

      for Round in 1 .. 300 loop
         RS.Process_Pending_Messages;
         exit when Cluster_Commit_In_Sync (26);
      end loop;

      Apply_Committed_Entries (RS.Get_Node (Leader).State'Access);
      Compact_If_Needed (RS.Get_Node (Leader).State'Access);

      Snapshot := RS.Node_Snapshot_Last_Index (Leader);
      First_Ix   := RS.Node_First_Retained_Log_Index (Leader);

      Assert
        (RS.Node_Has_Snapshot (Leader),
         "leader should compact after retention threshold");
      Assert
        (Retained_Entry_Count
           (RS.Get_Node (Leader).State.Node_State.Log) >=
           Get_Compact_Log_Retention,
         "physical log should retain a suffix for incremental catch-up");
      Assert
        (Base_Index (RS.Get_Node (Leader).State.Node_State.Log) <= Snapshot,
         "physical log should overlap the snapshot for catch-up");
      Assert
        (Has_Log_Entry_At (RS.Get_Node (Leader).State.Node_State, Snapshot),
         "snapshot index should remain readable for replication");
      Assert
        (First_Ix > Snapshot,
         "logical first retained index still follows snapshot metadata");

      Set_Compact_Threshold (100);
      Set_Compact_Log_Retention (0);
   end Test_Log_Retention_After_Compact;

   procedure Test_Compact_With_Commands_In_Flight
     (T : in out Test_Cases.Test_Case'Class)
   is
      Leader : ServerID_Type;
      Before : Integer;
   begin
      Banner ("Compact with commands in flight");
      Set_Compact_Threshold (4);
      RS.Initialize_System;
      Attach_Application_States;
      for A of App_States loop
         A.Sum := 0;
      end loop;

      Leader := RS.Elect_Leader (1, 50);
      Assert (Leader /= NULL_SERVER, "leader should be elected");
      Before := App_States (Leader).Sum;

      --  Sent back to back: compaction starts while later entries are
      --  appended but not committed yet.
      for I in 1 .. 8 loop
         RS.Send_Client_Command (Leader, Make_Command (I));
      end loop;
      RS.Run_Steps (200);
      Set_Compact_Threshold (100);

      for SID in App_States'Range loop
         Assert
           (App_States (SID).Sum = Before + 36,
            "node" & SID'Image & " must apply every command exactly once, sum ="
            & App_States (SID).Sum'Image & " leader" & Leader'Image);
      end loop;
   end Test_Compact_With_Commands_In_Flight;

end Test_Raft_Compaction;
