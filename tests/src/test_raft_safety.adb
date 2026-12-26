with Ada.Streams;      use Ada.Streams;
with AUnit.Assertions; use AUnit.Assertions;
with TestRaftSystem;
with Test_Raft;
with Test_Banners;
with Communication;
with Raft;             use Raft;
with Raft.Client;
with Raft.Messages;    use Raft.Messages;
with Raft.Node;        use Raft.Node;

package body Test_Raft_Safety is

   Suite_Name : constant String := "Raft Safety Tests";

   procedure Banner (Test_Name : String) is
   begin
      Test_Banners.Begin_Test (Suite_Name, Test_Name);
   end Banner;

   procedure No_Debug (Message : String) is null;

   package RS is new TestRaftSystem
     (SERVER_NUMBER => 3, Debug_Test_Message => No_Debug'Access);

   procedure Register_Tests (T : in out Raft_Safety_Tests) is
      use AUnit.Test_Cases.Registration;
   begin
      Register_Routine
        (T, Test_Conflicting_Suffix_Is_Removed'Access,
         "Conflicting suffix is removed");
      Register_Routine
        (T, Test_Empty_Log_Candidate_Loses'Access,
         "Empty log candidate loses");
      Register_Routine
        (T, Test_Old_Vote_Is_Not_Counted'Access, "Old vote is not counted");
      Register_Routine
        (T, Test_One_Vote_After_Step_Down'Access, "One vote after step down");
      Register_Routine
        (T, Test_First_Entry_Needs_Majority'Access,
         "First entry needs majority");
      Register_Routine
        (T, Test_Old_Append_Response_Is_Ignored'Access,
         "Old append response is ignored");
      Register_Routine
        (T, Test_Old_Snapshot_Does_Not_Rewind'Access,
         "Old snapshot does not rewind");
      Register_Routine
        (T, Test_Incomplete_Snapshot_Is_Refused'Access,
         "Incomplete snapshot is refused");
      Register_Routine
        (T, Test_Full_Pending_Table_Is_Busy'Access,
         "Full pending table is busy");
      Register_Routine
        (T, Test_Mixed_Snapshots_Are_Refused'Access,
         "Mixed snapshots are refused");
      Register_Routine
        (T, Test_Replaced_Command_Is_Not_Confirmed'Access,
         "Replaced command is not confirmed");
      Register_Routine
        (T, Test_New_Leader_Commits_Old_Entries'Access,
         "New leader commits old entries");
   end Register_Tests;

   function Name (T : Raft_Safety_Tests) return Message_String is
     (Format (Suite_Name));

   function Command (Value : Integer) return Command_Type is
     (new Test_Raft.Test_Command'(Value => Value));

   function Vote_Request
     (From : ServerID_Type; Term : Term_Type;
      Last : TransactionLogIndex_Type; Last_Term : Term_Type)
      return Request_Vote_Request
   is (Candidate_Term        => Term,
       Candidate_ID          => From,
       Last_Log_Index_Strict => Last,
       Last_Log_Term         => Last_Term);

   procedure Test_Conflicting_Suffix_Is_Removed
     (T : in out Test_Cases.Test_Case'Class)
   is
      AER : Append_Entries_Request;
   begin
      Banner ("Conflicting suffix is removed");
      RS.Initialize_System;

      --  Node 1 holds 1-2 like everyone, and 3-5 left over from term 1.
      for I in TransactionLogIndex_Type range 1 .. 5 loop
         RS.Set_Node_Log_Entry (1, I, 1, (C => null, T => 1));
      end loop;
      RS.Set_Node_Term (1, 2);

      --  The leader of term 2 replaces entry 3 (twice: first may be refused).
      AER.Leader_Term           := 2;
      AER.Leader_ID             := 2;
      AER.Prev_Log_Index_Strict := 2;
      AER.Prev_Log_Term         := 1;
      AER.Entries               := (others => (C => null, T => 0));
      AER.Entries (1)           := (C => null, T => 2);
      AER.Entries_Last_Strict   := 2;
      AER.Leader_Commit_Strict  := 1;
      RS.Inject_Message (1, AER);
      RS.Inject_Message (1, AER);

      Assert (RS.Node_Log_Term (1, 3) = 2, "entry 3 must be replaced");
      Assert
        (RS.Node_Last_Log_Index (1) = 3,
         "entries after the conflict must go, last ="
         & RS.Node_Last_Log_Index (1)'Image);

      --  Entry 3 is on a majority (1, 2). Node 3 lacks it.
      RS.Inject_Message (1, Vote_Request (3, 3, 5, 1));
      Assert
        (RS.Node_Voted_For (1) = NULL_SERVER,
         "no vote for a candidate that lacks a committed entry");
   end Test_Conflicting_Suffix_Is_Removed;

   procedure Test_Empty_Log_Candidate_Loses
     (T : in out Test_Cases.Test_Case'Class)
   is
      Leader : ServerID_Type;
   begin
      Banner ("Empty log candidate loses");
      RS.Initialize_System;
      RS.Connect_All_Nodes;
      RS.Disconnect_Node (3);
      Leader := RS.Elect_Leader (Starter => 1, Max_Epochs => 40);
      Assert (Leader = 1, "node 1 must lead");

      for I in 1 .. 3 loop
         RS.Send_Client_Command (Leader, Command (I));
         RS.Run_Steps (10);
      end loop;
      Assert (RS.Node_Commit_Index (1) = 4, "3 entries must be committed");
      Assert (RS.Node_Log_Upper_Bound (3) = 1, "node 3 must have no entry");

      --  Node 3 never saw a committed entry: it must not win.
      RS.Disconnect_Node (1);
      RS.Connect_Node (3);
      RS.Set_Node_Term (3, RS.Node_Term (2));
      RS.TimeOut_SID_Election_Timer (3);
      RS.Process_Pending_Messages;
      Assert
        (RS.Node_Voted_For (2) /= 3
         and then RS.Node_State (3) /= Raft.Node.LEADER,
         "a node with an empty log must not win against committed entries");
      RS.Connect_All_Nodes;
   end Test_Empty_Log_Candidate_Loses;

   procedure Test_Old_Vote_Is_Not_Counted
     (T : in out Test_Cases.Test_Case'Class) is
   begin
      Banner ("Old vote is not counted");
      RS.Initialize_System;
      RS.Set_Node_Term (1, 4);
      RS.TimeOut_SID_Election_Timer (1);
      Assert (RS.Node_Term (1) = 5, "candidate must be in term 5");

      RS.Inject_Message
        (1, Request_Vote_Response'
           (T => 4, Vote_Server_ID => 2, Vote_Granted => True));
      Assert
        (RS.Node_State (1) = CANDIDATE,
         "a vote given in term 4 must not count in term 5");

      RS.Inject_Message
        (1, Request_Vote_Response'
           (T => 5, Vote_Server_ID => 2, Vote_Granted => True));
      Assert (RS.Node_State (1) = LEADER, "a vote of term 5 must count");
   end Test_Old_Vote_Is_Not_Counted;

   procedure Test_One_Vote_After_Step_Down
     (T : in out Test_Cases.Test_Case'Class)
   is
      Heartbeat : Append_Entries_Request;
   begin
      Banner ("One vote after step down");
      RS.Initialize_System;
      RS.TimeOut_SID_Election_Timer (1);
      Assert (RS.Node_Voted_For (1) = 1, "a candidate votes for itself");

      Heartbeat.Leader_Term           := RS.Node_Term (1);
      Heartbeat.Leader_ID             := 2;
      Heartbeat.Prev_Log_Index_Strict := 1;
      Heartbeat.Prev_Log_Term         := 0;
      Heartbeat.Entries               := (others => (C => null, T => 0));
      Heartbeat.Entries_Last_Strict   := 1;
      Heartbeat.Leader_Commit_Strict  := 1;
      RS.Inject_Message (1, Heartbeat);
      Assert (RS.Node_State (1) = FOLLOWER, "node 1 must step down");

      RS.Inject_Message (1, Vote_Request (3, RS.Node_Term (1), 9, 1));
      Assert
        (RS.Node_Voted_For (1) = 1,
         "node 1 already voted in this term, voted_for ="
         & RS.Node_Voted_For (1)'Image);
   end Test_One_Vote_After_Step_Down;

   procedure Test_First_Entry_Needs_Majority
     (T : in out Test_Cases.Test_Case'Class)
   is
      package RS4 is new TestRaftSystem
        (SERVER_NUMBER => 4, Debug_Test_Message => No_Debug'Access);
      Leader : ServerID_Type;
      Cut    : Natural := 0;
   begin
      Banner ("First entry needs majority");
      RS4.Initialize_System;
      Leader := RS4.Elect_Leader (Starter => 1, Max_Epochs => 40);
      Assert (Leader /= NULL_SERVER, "a leader must be elected");
      for SID in 1 .. RS4.SYSTEM_SERVER_NUMBER loop
         if SID /= Leader and then Cut < 2 then
            RS4.Disconnect_Node (SID);
            Cut := Cut + 1;
         end if;
      end loop;
      RS4.Send_Client_Command (Leader, Command (1));
      RS4.Run_Steps (10);
      Assert
        (RS4.Node_Commit_Index (Leader) = 1,
         "the first entry, held by 2 of 4 nodes, must not be committed");
   end Test_First_Entry_Needs_Majority;

   procedure Test_Old_Append_Response_Is_Ignored
     (T : in out Test_Cases.Test_Case'Class)
   is
      Leader : ServerID_Type;
      Before : TransactionLogIndex_Type;
   begin
      Banner ("Old append response is ignored");
      RS.Initialize_System;
      RS.Connect_All_Nodes;
      for SID in 1 .. RS.SYSTEM_SERVER_NUMBER loop
         RS.Set_Node_Term (SID, 3);
      end loop;
      Leader := RS.Elect_Leader (Starter => 1, Max_Epochs => 40);
      Assert (Leader = 1, "node 1 must lead");
      RS.Send_Client_Command (Leader, Command (1));
      RS.Run_Steps (10);

      RS.Disconnect_Node (2);
      RS.Disconnect_Node (3);
      Before := RS.Node_Commit_Index (1);
      RS.Send_Client_Command (Leader, Command (2));

      --  Late answer to a request node 1 sent in an earlier term.
      RS.Inject_Message
        (1, Append_Entries_Response'
           (T                     => RS.Node_Term (1) - 1,
            SID                   => 2,
            Success               => True,
            Matching_Index_Strict => RS.Node_Log_Upper_Bound (1),
            others                => <>));
      Assert
        (RS.Node_Commit_Index (1) = Before,
         "a response of an old term must not commit anything");
      RS.Connect_All_Nodes;
   end Test_Old_Append_Response_Is_Ignored;

   --  First bytes of a snapshot: index then term, lowest byte first.
   function Header (Last, Term : Natural) return Snapshot_Chunk is
     (1      => Stream_Element (Last),
      5      => Stream_Element (Term),
      others => 0);

   function Chunk
     (Last, Term, Offset, Length : Natural; Done : Boolean)
      return Install_Snapshot_Request
   is (Leader_Term         => 9,
       Leader_ID           => 2,
       Last_Included_Index => TransactionLogIndex_Type (Last),
       Last_Included_Term  => Term_Type (Term),
       Offset              => Offset,
       Done                => Done,
       Data_Length         => Length,
       Data                =>
         (if Offset = 0 then Header (Last, Term) else (others => 0)));

   procedure Test_Old_Snapshot_Does_Not_Rewind
     (T : in out Test_Cases.Test_Case'Class)
   is
      Before : TransactionLogIndex_Type;
   begin
      Banner ("Old snapshot does not rewind");
      RS.Initialize_System;
      RS.Connect_All_Nodes;
      Assert (RS.Elect_Leader (1, 40) = 1, "node 1 must lead");
      for I in 1 .. 5 loop
         RS.Send_Client_Command (1, Command (I));
         RS.Run_Steps (10);
      end loop;
      Before := RS.Node_Commit_Index (3);
      Assert (Before = 6, "node 3 must have committed 5 entries");

      --  Delayed snapshot that stops at entry 2.
      RS.Inject_Message (3, Chunk (2, 1, 0, 8, True));
      Assert
        (RS.Node_Commit_Index (3) = Before,
         "the commit index must not go back, now"
         & RS.Node_Commit_Index (3)'Image);
   end Test_Old_Snapshot_Does_Not_Rewind;

   procedure Test_Incomplete_Snapshot_Is_Refused
     (T : in out Test_Cases.Test_Case'Class) is
   begin
      Banner ("Incomplete snapshot is refused");
      RS.Initialize_System;
      --  Three chunks sent, the second one is lost.
      RS.Inject_Message (3, Chunk (50, 1, 0, 512, False));
      RS.Inject_Message (3, Chunk (50, 1, 1024, 100, True));
      Assert
        (not RS.Node_Has_Snapshot (3),
         "a snapshot with a missing chunk must not be installed");
   end Test_Incomplete_Snapshot_Is_Refused;

   procedure Test_Full_Pending_Table_Is_Busy
     (T : in out Test_Cases.Test_Case'Class)
   is
      Upper : TransactionLogIndex_Type;
   begin
      Banner ("Full pending table is busy");
      RS.Initialize_System;
      RS.Connect_All_Nodes;
      Assert (RS.Elect_Leader (1, 40) = 1, "node 1 must lead");
      RS.Inject_Message
        (1, Request_Register_Client'(Communication.Request_Message_Type with
            null record));

      --  Nothing can commit, so every accepted command stays pending.
      RS.Disconnect_Node (2);
      RS.Disconnect_Node (3);
      for Serial in 1 .. MAX_PENDING_CLIENT_REQUESTS + 1 loop
         RS.Inject_Message
           (1, Request_Send_Command'
              (Command   => Command (Serial),
               Client_Id => 1,
               Serial    => Client_Serial_Type (Serial)));
      end loop;
      Upper := RS.Node_Log_Upper_Bound (1);

      --  Client retries the last one: it must not be logged a second time.
      RS.Inject_Message
        (1, Request_Send_Command'
           (Command   => Command (0),
            Client_Id => 1,
            Serial    =>
              Client_Serial_Type (MAX_PENDING_CLIENT_REQUESTS + 1)));
      Assert
        (RS.Node_Log_Upper_Bound (1) = Upper,
         "a retried command must not be appended twice");
      RS.Connect_All_Nodes;
   end Test_Full_Pending_Table_Is_Busy;

   procedure Test_Mixed_Snapshots_Are_Refused
     (T : in out Test_Cases.Test_Case'Class)
   is
      First, Last : Install_Snapshot_Request;
   begin
      Banner ("Mixed snapshots are refused");
      RS.Initialize_System;
      --  The leader compacts again between two chunks: the first one still
      --  belongs to the snapshot that stops at 50.
      First := Chunk (60, 1, 0, 512, False);
      First.Last_Included_Index := 50;
      Last  := Chunk (60, 1, 512, 100, True);
      RS.Inject_Message (3, First);
      RS.Inject_Message (3, Last);
      Assert
        (not RS.Node_Has_Snapshot (3),
         "chunks of two snapshots must not be put together");

      --  The same chunks from a single snapshot are fine.
      RS.Inject_Message (3, Chunk (60, 1, 0, 512, False));
      RS.Inject_Message (3, Last);
      Assert
        (RS.Node_Has_Snapshot (3) and then RS.Node_Commit_Index (3) = 61,
         "a complete snapshot must be installed");
   end Test_Mixed_Snapshots_Are_Refused;

   procedure Test_Replaced_Command_Is_Not_Confirmed
     (T : in out Test_Cases.Test_Case'Class)
   is
      Inbox  : aliased Raft.Client.Response_Inbox;
      Retry  : constant Request_Send_Command :=
        (Command => Command (1), Client_Id => 1, Serial => 1);
      Before : TransactionLogIndex_Type;

      function Confirmed return Boolean is
         Found  : Boolean := True;
         Result : Boolean := False;
      begin
         while Found loop
            declare
               M : constant Communication.Message_Type'Class :=
                 Raft.Client.Try_Dequeue (Inbox, Found);
            begin
               if Found and then M in Response_Send_Command
                 and then Response_Send_Command (M).Command_Committed
               then
                  Result := True;
               end if;
            end;
         end loop;
         return Result;
      end Confirmed;
   begin
      Banner ("Replaced command is not confirmed");
      RS.Initialize_System;
      RS.Connect_All_Nodes;
      Raft.Client.Create_Inbox (Inbox);
      Raft.Client.Attach_Inbox_To_Node
        (RS.Get_Node (1), Inbox'Unchecked_Access);
      Assert (RS.Elect_Leader (1, 40) = 1, "node 1 must lead");
      RS.Inject_Message
        (1, Request_Register_Client'(Communication.Request_Message_Type with
            null record));

      --  Node 1 is cut off with the client's command. Node 2 takes over and
      --  commits another command at the same place.
      RS.Disconnect_Node (1);
      RS.Inject_Message (1, Retry);
      RS.TimeOut_SID_Election_Timer (2);
      RS.Process_Pending_Messages;
      Assert (RS.Node_State (2) = LEADER, "node 2 must lead");
      RS.Send_Client_Command (2, Command (99));
      RS.Run_Steps (10);
      RS.Connect_Node (1);
      RS.Run_Steps (10);

      --  Node 1 leads again and commits something.
      RS.TimeOut_SID_Election_Timer (1);
      RS.Process_Pending_Messages;
      Assert (RS.Node_State (1) = LEADER, "node 1 must lead again");
      RS.Send_Client_Command (1, Command (100));
      RS.Run_Steps (10);
      Assert
        (not Confirmed, "the client's command was replaced, not committed");

      Before := RS.Node_Log_Upper_Bound (1);
      RS.Inject_Message (1, Retry);
      RS.Run_Steps (10);
      Assert
        (RS.Node_Log_Upper_Bound (1) = Before + 1 and then Confirmed,
         "the retry must be executed");
   end Test_Replaced_Command_Is_Not_Confirmed;

   procedure Test_New_Leader_Commits_Old_Entries
     (T : in out Test_Cases.Test_Case'Class) is
   begin
      Banner ("New leader commits old entries");
      RS.Initialize_System;
      RS.Connect_All_Nodes;
      --  Nodes 1 and 2 hold an entry of term 1 nobody committed.
      for SID in ServerID_Type range 1 .. 2 loop
         RS.Set_Node_Log_Entry (SID, 1, 1, (C => null, T => 1));
         RS.Set_Node_Term (SID, 1);
      end loop;
      RS.TimeOut_SID_Election_Timer (1);
      RS.Process_Pending_Messages;
      Assert (RS.Node_State (1) = LEADER, "node 1 must lead");
      RS.Run_Steps (10);
      Assert
        (RS.Node_Commit_Index (1) > 1,
         "inherited entries must commit without waiting for a client");
   end Test_New_Leader_Commits_Old_Entries;

end Test_Raft_Safety;
