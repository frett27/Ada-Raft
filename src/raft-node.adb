--  with Ada.Streams.Stream_IO; use Ada.Streams.Stream_IO;
with Ada.Text_IO; use Ada.Text_IO;
with Ada.Text_IO.Text_Streams;
with Ada.Strings.Fixed; use Ada.Strings.Fixed;
with Ada.Strings.Unbounded; use Ada.Strings.Unbounded;

with Ada.Tags; use Ada.Tags;

with Raft.Snapshot; use Raft.Snapshot;
with Raft.Log_Storage; use Raft.Log_Storage;
with Raft.Rules;
with Raft.Sessions; use Raft.Sessions;
with Raft.Snapshot_Transfer;
with Raft.State_Machine; use Raft.State_Machine;

package body Raft.Node is

   Debug_Logging : Boolean := False;

   procedure Set_Debug_Logging (Enabled : Boolean) is
   begin
      Debug_Logging := Enabled;
   end Set_Debug_Logging;

   function Debug_Logging_Enabled return Boolean is
   begin
      return Debug_Logging;
   end Debug_Logging_Enabled;

   function Log_Upper_Bound_Strict (NS : Raft_Node_State)
     return TransactionLogIndex_Type
   is
   begin
      return Upper_Bound (NS.Log);
   end Log_Upper_Bound_Strict;

   procedure Debug_Put_Line (Node : Raft_Node_Access; S : String) is
   begin
      if not Debug_Logging then
         return;
      end if;
      Put_Line ("[" & Node.State.Current_Id'Image & "] " & S);
   end Debug_Put_Line;

   procedure Debug_Put_Line
     (State_Machine : Raft_State_Machine'Class; S : String)
   is
   begin
      if not Debug_Logging then
         return;
      end if;
      Put_Line ("[" & State_Machine.MState.Current_Id'Image & "] " & S);
   end Debug_Put_Line;

   function Id_Image (Id : ServerID_Type) return String is
   begin
      return Trim (Id'Image, Ada.Strings.Left);
   end Id_Image;

   procedure Resolve_Client_Commands (MState : RaftNodeStruct_Access);

   --  The snapshot just changed: transfers restart from its first byte, and
   --  followers whose next entries are gone are tried just after it.
   procedure Restart_Followers_After_Compact (MState : RaftNodeStruct_Access)
   is
      NS : Raft_Node_State renames MState.Node_State;
   begin
      MState.Snapshot_Send_Offset := (others => 0);
      for Next of MState.Leader_State.Next_Index_Strict loop
         if Next < Base_Index (NS.Log) then
            Next := Raft.Rules.Upper (Mark (NS));
         end if;
      end loop;
   end Restart_Followers_After_Compact;

   procedure After_Commit_Advanced (MState : RaftNodeStruct_Access) is
      Before : constant Raft.Rules.Snapshot_Mark := Mark (MState.Node_State);
   begin
      Apply_Committed_Entries (MState);
      --  Needs the terms of the applied entries: before compaction.
      Resolve_Client_Commands (MState);
      Compact_If_Needed (MState);
      if Raft.Rules."/=" (Mark (MState.Node_State), Before) then
         Restart_Followers_After_Compact (MState);
      end if;
   end After_Commit_Advanced;

   procedure Apply_Committed_Entries (MState : RaftNodeStruct_Access) is
      NS : Raft_Node_State renames MState.Node_State;
   begin
      while MState.Last_Applied_Strict < MState.Commit_Index_Strict loop
         declare
            C : constant Command_Type :=
              Log_Entry_At (NS, MState.Last_Applied_Strict).C;
         begin
            if MState.Application_State /= null and then C /= null then
               Apply_Command (MState.Application_State.all, C);
            end if;
         end;
         MState.Last_Applied_Strict :=
           TransactionLogIndex_Type'Succ (MState.Last_Applied_Strict);
      end loop;
   end Apply_Committed_Entries;

   procedure Deliver_Client_Response
     (MState : RaftNodeStruct_Access; M : Message_Type'Class)
   is
   begin
      if MState.Client_Inbox /= null then
         Message_Type'Class'Output (MState.Client_Inbox, M);
      end if;
   end Deliver_Client_Response;

   procedure Clear_Known_Leader (MState : RaftNodeStruct_Access) is
   begin
      MState.Known_Leader_Id := NULL_SERVER;
   end Clear_Known_Leader;

   procedure Remember_Leader
     (MState : RaftNodeStruct_Access; Leader_Id : ServerID_Type)
   is
   begin
      if Leader_Id /= NULL_SERVER then
         MState.Known_Leader_Id := Leader_Id;
      end if;
   end Remember_Leader;

   procedure Send_Not_Leader_Response
     (Machine_State : in out Raft_State_Machine'Class;
      Client_Id     : Client_Id_Type;
      Serial        : Client_Serial_Type)
   is
      Leader : constant ServerID_Type :=
        Machine_State.MState.Known_Leader_Id;
   begin
      if Machine_State.MState.Current_Raft_State = Raft.Node.LEADER then
         return;
      end if;

      if Machine_State.MState.Client_Inbox = null then
         return;
      end if;

      Deliver_Client_Response
        (Machine_State.MState,
         Response_Send_Command'
           (Command_Committed => False,
            Not_Leader        => True,
            Error             => Leader = NULL_SERVER,
            Busy              => False,
            Leader_Id         => Leader,
            Client_Id         => Client_Id,
            Serial            => Serial,
            Log_Index         => TransactionLogIndex_Type'First));
   end Send_Not_Leader_Response;

   --  Leader's answer to a client command.
   procedure Answer_Command
     (MState    : RaftNodeStruct_Access;
      Client_Id : Client_Id_Type;
      Serial    : Client_Serial_Type;
      Committed : Boolean := False;
      Error     : Boolean := False;
      Busy      : Boolean := False;
      Log_Index : TransactionLogIndex_Type := TransactionLogIndex_Type'First)
   is
   begin
      Deliver_Client_Response
        (MState,
         Response_Send_Command'
           (Command_Committed => Committed,
            Not_Leader        => False,
            Error             => Error,
            Busy              => Busy,
            Leader_Id         => MState.Current_Id,
            Client_Id         => Client_Id,
            Serial            => Serial,
            Log_Index         => Log_Index));
   end Answer_Command;

   --  Every node does this, so that a leader that lost and regained its role
   --  still recognizes a retried command.
   procedure Resolve_Client_Commands (MState : RaftNodeStruct_Access) is
      NS      : Raft_Node_State renames MState.Node_State;
      Success : Boolean;
   begin
      for I in MState.Pending_Client_Requests'Range loop
         declare
            Pending : constant Pending_Entry :=
              MState.Pending_Client_Requests (I);
         begin
            if Pending.Active
              and then Pending.Log_Index < MState.Last_Applied_Strict
            then
               Resolve
                 (MState.Client_Sessions,
                  MState.Pending_Client_Requests,
                  I,
                  Log_Term_At (NS, Pending.Log_Index),
                  Success);
               if Success and then MState.Current_Raft_State = LEADER then
                  Answer_Command
                    (MState, Pending.Client_Id, Pending.Serial,
                     Committed => True,
                     Log_Index => Pending.Log_Index);
               end if;
            end if;
         end;
      end loop;
   end Resolve_Client_Commands;

   --  Another leader may have replaced commands we were waiting for. Forget
   --  them, otherwise their retries would be ignored forever.
   procedure Forget_Replaced_Commands (MState : RaftNodeStruct_Access) is
      Log : Shifted_Log renames MState.Node_State.Log;
   begin
      for P of MState.Pending_Client_Requests loop
         if P.Active and then Get (Log, P.Log_Index).T /= P.Term then
            P.Active := False;
         end if;
      end loop;
   end Forget_Replaced_Commands;

   procedure Handle_Client_Request_As_Non_Leader
     (Machine_State : in out Raft_State_Machine'Class;
      Client_Id     : Client_Id_Type;
      Serial        : Client_Serial_Type)
   is
   begin
      Send_Not_Leader_Response (Machine_State, Client_Id, Serial);
   end Handle_Client_Request_As_Non_Leader;

   procedure Send_Next_Snapshot_Chunk_To_Follower
     (Machine_State : in out Raft_State_Machine_Leader;
      Server        : ServerID_Type)
   is
      MState : RaftNodeStruct renames Machine_State.MState.all;
      NS     : Raft_Node_State renames MState.Node_State;
      Offset : Natural renames MState.Snapshot_Send_Offset (Server);
      Req    : Install_Snapshot_Request;
   begin
      if not NS.Has_Snapshot or else NS.Snapshot_Data_Length = 0 then
         return;
      end if;

      if not MState.Snapshot_Send_Active (Server)
        or else Offset >= NS.Snapshot_Data_Length
      then
         MState.Snapshot_Send_Active (Server) := True;
         Offset := 0;
      end if;

      Req.Leader_Term         := NS.Current_Term;
      Req.Leader_ID           := MState.Current_Id;
      Req.Last_Included_Index := NS.Snapshot_Last_Included_Index;
      Req.Last_Included_Term  := NS.Snapshot_Last_Included_Term;
      Req.Offset              := Offset;
      Raft.Snapshot_Transfer.Next_Chunk
        (NS.Snapshot_Data, NS.Snapshot_Data_Length, Offset,
         Req.Data, Req.Data_Length, Req.Done);

      Offset := Offset + Req.Data_Length;
      if Req.Done then
         --  Not counted as a match yet: a chunk may have been lost. The
         --  follower confirms with its next AppendEntries response.
         MState.Snapshot_Send_Active (Server) := False;
         MState.Leader_State.Next_Index_Strict (Server) :=
           Raft.Rules.Upper (Mark (NS));
      end if;

      Debug_Put_Line
        (Machine_State,
         "[ leader " & Id_Image (MState.Current_Id) &
         " replication ] InstallSnapshot to " & Server'Image &
         " snapshot=" & NS.Snapshot_Last_Included_Index'Image &
         " offset=" & Req.Offset'Image & " done=" & Req.Done'Image);

      Machine_State.Sending_Message (MState, Server, Req);
   end Send_Next_Snapshot_Chunk_To_Follower;

   procedure Dump_Logs (Machine_State : Raft_State_Machine'Class) is
      U : Unbounded_String := To_Unbounded_String ("");
      NS : constant Raft_Node_State := Machine_State.MState.Node_State;
      First_Ix : constant TransactionLogIndex_Type :=
        First_Retained_Log_Index (NS);
      Last_Ix  : constant TransactionLogIndex_Type := Last_Log_Index (NS);
   begin
      if not Debug_Logging then
         return;
      end if;
      if Last_Ix >= First_Ix then
         for I in First_Ix .. Last_Ix loop
            declare
               Log_Entry : constant Command_And_Term_Entry_Type :=
                 Get (NS.Log, I);
               S : constant String :=
                 "(" & Image (Log_Entry.C) & "," & Log_Entry.T'Image & ") ";
            begin
               Append (U, S);
            end;
         end loop;
      end if;
      Debug_Put_Line (Machine_State, To_String (U));
   end Dump_Logs;

   --------------------------------------------------------------------------
   --  persistent state handling

   procedure Save_State_To_File (State : RaftNodeStruct; FileName : String) is

      F : File_Type;
      S : Ada.Text_IO.Text_Streams.Stream_Access;
   begin
      Create (F, Out_File, FileName);
      S := Text_Streams.Stream (F);
      RaftNodeStruct'Output (S, State);

      Flush (F);
      Close (F);

   end Save_State_To_File;

   procedure Load_State_From_File
     (Filename : String; State : out RaftNodeStruct)
   is
      F : File_Type;
      S : Ada.Text_IO.Text_Streams.Stream_Access;
   begin
      Open (F, In_File, Filename);
      S     := Text_Streams.Stream (F);
      State := RaftNodeStruct'Input (S);
      Close (F);
   end Load_State_From_File;

   ----------------------------------------------------
   --  Machine handling

   procedure Create_Machine
     (Machine           : out Raft_Node_Access; SID : ServerID_Type;
      Server_Number     :     ServerID_Type; Timer_Start : Start_Timer;
      Timer_Cancel      :     Cancel_Timer; Sending_Message : Message_Sending;
      App_State         : Raft.State_Machine.Application_State_Access)
   is
   begin
      Machine := new Raft_Node (Server_Number);

      declare
         RStruct : constant RaftNodeStruct_Access := Machine.State'Access;
      begin

         RStruct.Current_Raft_State := FOLLOWER;
         RStruct.Current_Id         := SID;
         RStruct.Application_State  := App_State;

         --  read state from file, or create it
         RStruct.Node_State.Current_Term           := 0;
         RStruct.Node_State.Voted_For              := NULL_SERVER;
         Clear (RStruct.Node_State.Log);

         Machine.Current_Machine_State := Machine.MState_Follower'Access;

         --  state is by reference, to be shared between state machine
         --  implemention
         Machine.MState_Candidate.MState          := Machine.State'Access;
         Machine.MState_Candidate.Timer_Start     := Timer_Start;
         Machine.MState_Candidate.Timer_Cancel    := Timer_Cancel;
         Machine.MState_Candidate.Sending_Message := Sending_Message;

         Machine.MState_Follower.MState          := Machine.State'Access;
         Machine.MState_Follower.Timer_Start     := Timer_Start;
         Machine.MState_Follower.Timer_Cancel    := Timer_Cancel;
         Machine.MState_Follower.Sending_Message := Sending_Message;

         Machine.MState_Leader.MState          := Machine.State'Access;
         Machine.MState_Leader.Timer_Start     := Timer_Start;
         Machine.MState_Leader.Timer_Cancel    := Timer_Cancel;
         Machine.MState_Leader.Sending_Message := Sending_Message;

         Switch_To_State (Machine, FOLLOWER);

      end;
   end Create_Machine;

   procedure Set_Client_Inbox
     (Machine : Raft_Node_Access; Inbox : Message_Buffer_Access)
   is
   begin
      Machine.State.Client_Inbox := Inbox;
   end Set_Client_Inbox;

   procedure Start_Election_Entering_Candidate_State
     (Machine_State : in out Raft_State_Machine_Candidate)
   is
      MState  : RaftNodeStruct renames Machine_State.MState.all;
      NS      : Raft_Node_State renames MState.Node_State;
      Started : Boolean;
   begin
      Clear_Known_Leader (Machine_State.MState);
      Machine_State.Votes := (others => False);

      --  §5.2
      Raft.Rules.Begin_Candidacy
        (MState.Current_Id, NS.Current_Term, NS.Voted_For, Started);
      if not Started then
         return;
      end if;

      for I in 1 .. MState.Server_Number loop
         if I /= MState.Current_Id then
            Machine_State.Sending_Message
              (MState, I,
               Request_Vote_Request'
                 (Candidate_Term        => NS.Current_Term,
                  Candidate_ID          => MState.Current_Id,
                  Last_Log_Index_Strict => Last_Log_Index (NS),
                  Last_Log_Term         =>
                    Core.Last_Term (NS.Log, Mark (NS))));
         end if;
      end loop;
   end Start_Election_Entering_Candidate_State;

   --  Term and sender of a message between servers; NULL_SERVER for others.
   procedure Read_Origin
     (M      : Message_Type'Class;
      Term   : out Term_Type;
      Sender : out ServerID_Type)
   is
   begin
      Term   := 0;
      Sender := NULL_SERVER;

      if M in Request_Vote_Request then
         Term   := Request_Vote_Request (M).Candidate_Term;
         Sender := Request_Vote_Request (M).Candidate_ID;
      elsif M in Append_Entries_Request then
         Term   := Append_Entries_Request (M).Leader_Term;
         Sender := Append_Entries_Request (M).Leader_ID;
      elsif M in Install_Snapshot_Request then
         Term   := Install_Snapshot_Request (M).Leader_Term;
         Sender := Install_Snapshot_Request (M).Leader_ID;
      elsif M in Request_Vote_Response then
         Term   := Request_Vote_Response (M).T;
         Sender := Request_Vote_Response (M).Vote_Server_ID;
      elsif M in Append_Entries_Response then
         Term   := Append_Entries_Response (M).T;
         Sender := Append_Entries_Response (M).SID;
      elsif M in Install_Snapshot_Response then
         Term   := Install_Snapshot_Response (M).T;
         Sender := Install_Snapshot_Response (M).SID;
      end if;
   end Read_Origin;

   procedure Reset_Election_Timer (Machine : Raft_Node_Access) is
   begin
      Machine.Current_Machine_State.Timer_Cancel
        (Machine.Current_Machine_State.MState.all, Election_Timer);
      Machine.Current_Machine_State.Timer_Start
        (Machine.Current_Machine_State.MState.all, Election_Timer);
   end Reset_Election_Timer;

   procedure Switch_To_State
     (Machine : Raft_Node_Access; New_State : RaftWishedStateEnum)
   is
      Empty_Entry : TransactionLogIndex_Type;
   begin
      case New_State is
         when FOLLOWER =>
            Debug_Put_Line (Machine, "[Switching to follower state]");
            --     ("[Switching to follower state for " &
            --      Machine.State.Current_Id'Image & "]");
            Machine.Current_Machine_State := Machine.MState_Follower'Access;
            Machine.Current_Machine_State.MState.Current_Raft_State :=
              FOLLOWER;

            Machine.Current_Machine_State.Timer_Cancel
              (Machine.Current_Machine_State.MState.all, Heartbeat_Timer);

            Machine.Current_Machine_State.Timer_Cancel
              (Machine.Current_Machine_State.MState.all, Election_Timer);

            Machine.Current_Machine_State.Timer_Start
              (Machine.Current_Machine_State.MState.all, Election_Timer);

         when CANDIDATE =>
            Debug_Put_Line (Machine, "[Switching to candidate state]");
            --     ("[Switching to candidate state for " &
            --      Machine.State.Current_Id'Image & "]");
            Machine.Current_Machine_State := Machine.MState_Candidate'Access;
            Machine.Current_Machine_State.MState.Current_Raft_State :=
              CANDIDATE;

            Machine.Current_Machine_State.Timer_Cancel
              (Machine.Current_Machine_State.MState.all, Heartbeat_Timer);

            Machine.Current_Machine_State.Timer_Cancel
              (Machine.Current_Machine_State.MState.all, Election_Timer);

            Machine.Current_Machine_State.Timer_Start
              (Machine.Current_Machine_State.MState.all, Election_Timer);

            --  increment term
            Start_Election_Entering_Candidate_State (Machine.MState_Candidate);

         when LEADER =>
            Debug_Put_Line (Machine, "[Switching to LEADER state]");

            --  defined the state
            Machine.Current_Machine_State := Machine.MState_Leader'Access;
            Machine.Current_Machine_State.MState.Current_Raft_State := LEADER;

            --  Entries of older terms commit only along with one of this
            --  term (§8): do not wait for a client to send it.
            if Machine.State.Commit_Index_Strict <
                Upper_Bound (Machine.State.Node_State.Log)
              and then not Is_Full (Machine.State.Node_State.Log)
            then
               Command_Log.Append
                 (Machine.State.Node_State.Log,
                  (C => null, T => Machine.State.Node_State.Current_Term),
                  Empty_Entry);
            end if;

            --  nothing is known about the followers yet
            Machine.State.Leader_State :=
              (Server_Number      => Machine.Server_Number,
               Next_Index_Strict  =>
                 (others => Log_Upper_Bound_Strict (Machine.State.Node_State)),
               Match_Index_Strict =>
                 (others => TransactionLogIndex_Type'First));
            Forget_Replaced_Commands (Machine.State'Access);

            Machine.State.Snapshot_Send_Offset := (others => 0);
            Machine.State.Snapshot_Send_Active := (others => False);

            Machine.Current_Machine_State.Timer_Cancel
              (Machine.Current_Machine_State.MState.all, Election_Timer);

            --  Start or reset the heartbeat timer
            Machine.Current_Machine_State.Timer_Cancel
              (Machine.Current_Machine_State.MState.all, Heartbeat_Timer);

            Machine.Current_Machine_State.Timer_Start
              (Machine.Current_Machine_State.MState.all, Heartbeat_Timer);

            Handle_Leader_Send_Append_Entries (Machine.MState_Leader);

         when NO_CHANGES =>
            null;
      end case;
   end Switch_To_State;

   --  §5.2, §5.4: vote for at most one candidate per term, with a log at least
   --  as up to date as ours.
   procedure Handle_Vote_Request
     (Machine : Raft_Node_Access; Req : Request_Vote_Request)
   is
      NS      : Raft_Node_State renames Machine.State.Node_State;
      Granted : Boolean;
   begin
      Raft.Rules.Decide_Vote
        (Request_Term => Req.Candidate_Term,
         Candidate    => Req.Candidate_ID,
         Up_To_Date   =>
           Raft.Rules.Is_Up_To_Date
             (Candidate_Term  => Req.Last_Log_Term,
              Candidate_Index => Req.Last_Log_Index_Strict,
              Voter_Term      => Core.Last_Term (NS.Log, Mark (NS)),
              Voter_Index     => Last_Log_Index (NS)),
         Current_Term => NS.Current_Term,
         Voted_For    => NS.Voted_For,
         Granted      => Granted);

      Debug_Put_Line
        (Machine,
         "[vote for " & Req.Candidate_ID'Image & " in term " &
         Req.Candidate_Term'Image & " : " & Granted'Image & "]");

      if Granted then
         Reset_Election_Timer (Machine);
      end if;
      Machine.Current_Machine_State.Sending_Message
        (Machine.State, Req.Candidate_ID,
         Request_Vote_Response'
           (Vote_Granted   => Granted,
            Vote_Server_ID => Machine.State.Current_Id,
            T              => NS.Current_Term));
   end Handle_Vote_Request;

   --- General message handling
   procedure Handle_Message
     (Machine : Raft_Node_Access; M : Message_Type'Class)
   is
      New_State   : RaftWishedStateEnum := NO_CHANGES;
      NS          : Raft_Node_State renames Machine.State.Node_State;
      Term        : Term_Type;
      Sender      : ServerID_Type;
      Is_Newer    : Boolean;
      From_Leader : constant Boolean :=
        M in Append_Entries_Request or else M in Install_Snapshot_Request;
   begin
      Debug_Put_Line
        (Machine,
         "[State: " & RaftStateEnum'Image (Machine.State.Current_Raft_State) &
         ", Term: " & NS.Current_Term'Image & "] ");
      Debug_Put_Line
        (Machine,
         "[Received_message: " & Ada.Tags.Expanded_Name (M'Tag) & "] ");

      Read_Origin (M, Term, Sender);
      if Sender > Machine.State.Server_Number then
         Debug_Put_Line (Machine, "[Unknown server, message ignored]");
         return;
      end if;

      Raft.Rules.Observe_Term (Term, NS.Current_Term, NS.Voted_For, Is_Newer);
      if Is_Newer then
         Clear_Known_Leader (Machine.State'Access);
         Switch_To_State (Machine, FOLLOWER);
      elsif From_Leader and then Term = NS.Current_Term then
         --  §5.2: this term has a leader, and it is not us
         if Machine.State.Current_Raft_State /= FOLLOWER
           and then Sender /= Machine.State.Current_Id
         then
            Switch_To_State (Machine, FOLLOWER);
         else
            Reset_Election_Timer (Machine);
         end if;
      end if;

      if M in Request_Vote_Request then
         Handle_Vote_Request (Machine, Request_Vote_Request (M));
         return;
      end if;

      --  other state specific messages, delegate to state
      Machine.Current_Machine_State.Handle_Message_Machine_State
        (M, New_State);

      Debug_Put_Line
        (Machine,
         "[New_State: " & RaftWishedStateEnum'Image (New_State) & "]");

      Switch_To_State (Machine, New_State);

   end Handle_Message;

   ----------------------------------------------------
   --  States

   --  A stale request is answered in every state, so that the old leader
   --  learns the new term. Only a follower stores entries.
   procedure Handle_AppendEntries_Request
     (Machine_State : in out Raft_State_Machine'Class;
      M             : Append_Entries_Request'Class)
   is
      MState     : RaftNodeStruct renames Machine_State.MState.all;
      NS         : Raft_Node_State renames MState.Node_State;
      Old_Commit : constant TransactionLogIndex_Type :=
        MState.Commit_Index_Strict;
      Result     : Core.Append_Result :=
        (Accepted      => False,
         Position      => TransactionLogIndex_Type'First,
         Conflict_Term => 0);
   begin
      if M.Leader_Term >= NS.Current_Term then
         --  Malformed requests are dropped.
         if MState.Current_Raft_State /= FOLLOWER
           or else M.Entries_Last_Strict > M.Entries'Last + 1
           or else M.Prev_Log_Index_Strict = TransactionLogIndex_Type'Last
         then
            return;
         end if;

         Remember_Leader (Machine_State.MState, M.Leader_ID);

         --  (1, 0) on the wire: no entry before the ones sent.
         Core.Append_Entries
           (L             => NS.Log,
            S             => Mark (NS),
            Commit        => MState.Commit_Index_Strict,
            Prev_Upper    =>
              (if M.Prev_Log_Index_Strict = 1 and then M.Prev_Log_Term = 0
               then 1
               else M.Prev_Log_Index_Strict + 1),
            Prev_Term     => M.Prev_Log_Term,
            Entries       => M.Entries,
            Count         => Natural (M.Entries_Last_Strict) - 1,
            Leader_Commit => M.Leader_Commit_Strict,
            Result        => Result);

         Dump_Logs (Machine_State);
         if MState.Commit_Index_Strict > Old_Commit then
            After_Commit_Advanced (Machine_State.MState);
         end if;
      end if;

      Debug_Put_Line
        (Machine_State,
         "[Append_entries Response for " & Id_Image (MState.Current_Id) &
         " Success: " & Result.Accepted'Image &
         " Matching_Index_Strict: " & Result.Position'Image &
         " Commit: " & MState.Commit_Index_Strict'Image & "]");

      Machine_State.Sending_Message
        (MState, M.Leader_ID,
         Append_Entries_Response'
           (T                     => NS.Current_Term,
            SID                   => MState.Current_Id,
            Success               => Result.Accepted,
            Matching_Index_Strict => Result.Position,
            Conflict_Term         => Result.Conflict_Term));
   end Handle_AppendEntries_Request;

   procedure Handle_InstallSnapshot_Request
     (Machine_State : in out Raft_State_Machine'Class;
      M             : Install_Snapshot_Request)
   is
      MState : RaftNodeStruct renames Machine_State.MState.all;
      NS     : Raft_Node_State renames MState.Node_State;
      Stored : Boolean;
   begin
      if M.Leader_Term >= NS.Current_Term then
         if MState.Current_Raft_State /= FOLLOWER then
            return;
         end if;

         Remember_Leader (Machine_State.MState, M.Leader_ID);
         Raft.Snapshot_Transfer.Receive_Chunk
           (MState.Incoming_Snapshot,
            M.Last_Included_Index, M.Last_Included_Term,
            M.Offset, M.Data, M.Data_Length, Stored);

         if Stored and then M.Done then
            MState.Incoming_Snapshot.Active := False;
            Apply_Install_Snapshot
              (Machine_State.MState,
               M.Last_Included_Index,
               M.Last_Included_Term,
               MState.Incoming_Snapshot.Data,
               MState.Incoming_Snapshot.Length);
         end if;
      end if;

      Machine_State.Sending_Message
        (MState, M.Leader_ID,
         Install_Snapshot_Response'
           (T => NS.Current_Term, SID => MState.Current_Id));
   end Handle_InstallSnapshot_Request;

   --  General Message handling
   overriding procedure Handle_Message_Machine_State
     (Machine_State          : in out Raft_State_Machine_Candidate;
      M                      : Message_Type'Class;
      New_Raft_State_Machine :    out RaftWishedStateEnum)
   is
   begin
      New_Raft_State_Machine := NO_CHANGES;
      Debug_Put_Line
        (Machine_State,
         "[Candidate got a message " & Ada.Tags.Expanded_Name (M'Tag) & "]");

      if M'Tag = Timer_Timeout'Tag then
         --  heartbeat timeout ?

         if Timer_Timeout (M).Timer_Instance = Election_Timer then
            Debug_Put_Line
              (Machine_State,
               "[Election Timeout for candidate, retrigger a vote]");

            --  restart election
            Start_Election_Entering_Candidate_State (Machine_State);

            --  Start or reset the election timer
            Machine_State.Timer_Cancel
              (Machine_State.MState.all, Election_Timer);

            Machine_State.Timer_Start
              (Machine_State.MState.all, Election_Timer);

            return;

         end if;
      elsif M'Tag = Append_Entries_Request'Tag then
         Handle_AppendEntries_Request
           (Machine_State, Append_Entries_Request (M));
      elsif M'Tag = Install_Snapshot_Request'Tag then
         Handle_InstallSnapshot_Request
           (Machine_State, Install_Snapshot_Request (M));
      elsif M'Tag = Request_Send_Command'Tag then
         declare
            RSC : constant Request_Send_Command := Request_Send_Command (M);
         begin
            Handle_Client_Request_As_Non_Leader
              (Machine_State, RSC.Client_Id, RSC.Serial);
         end;
         return;
      elsif M'Tag = Request_Register_Client'Tag then
         declare
            Known : constant ServerID_Type :=
              Machine_State.MState.Known_Leader_Id;
         begin
            Deliver_Client_Response
              (Machine_State.MState,
               Response_Register_Client'
                 (Client_Id  => NO_CLIENT_ID,
                  Not_Leader => True,
                  Error      => Known = NULL_SERVER,
                  Busy       => False,
                  Leader_Id  => Known));
         end;
         return;
      elsif M'Tag = Request_Client_Query'Tag then
         declare
            Query : constant Request_Client_Query := Request_Client_Query (M);
         begin
            Deliver_Client_Response
              (Machine_State.MState,
               Response_Client_Query'
                 (Success    => False,
                  Not_Leader => True,
                  Leader_Id  => Machine_State.MState.Known_Leader_Id,
                  Client_Id  => Query.Client_Id,
                  Serial     => Query.Serial));
         end;
         return;
      elsif M'Tag = Request_Client_Watchdog'Tag then
         declare
            Watchdog : constant Request_Client_Watchdog :=
              Request_Client_Watchdog (M);
         begin
            Deliver_Client_Response
              (Machine_State.MState,
               Response_Client_Watchdog'
                 (Alive      => False,
                  Not_Leader => True,
                  Error      => Machine_State.MState.Known_Leader_Id = NULL_SERVER,
               Busy       => False,
                  Leader_Id  => Machine_State.MState.Known_Leader_Id,
                  Client_Id  => Watchdog.Client_Id));
         end;
         return;
      elsif M'Tag = Request_Vote_Response'Tag then
         Debug_Put_Line (Machine_State, "[Candidate got a vote response]");
         declare
            RVR : constant Request_Vote_Response := Request_Vote_Response (M);
         begin
            Raft.Rules.Record_Vote
              (Machine_State.Votes,
               From          => RVR.Vote_Server_ID,
               Vote_Granted  => RVR.Vote_Granted,
               Response_Term => RVR.T,
               Current_Term  => Machine_State.MState.Node_State.Current_Term);

            if Raft.Rules.Has_Majority
              (Machine_State.Votes, Machine_State.MState.Current_Id)
            then
               New_Raft_State_Machine := LEADER;
            end if;
         end;
      end if;

   end Handle_Message_Machine_State;

   --- this function handle the append entries response
   procedure Handle_Leader_Append_Entries_Response
     (Machine_State : in out Raft_State_Machine_Leader;
      Res           : Append_Entries_Response)
   is
      MState     : RaftNodeStruct renames Machine_State.MState.all;
      NS         : Raft_Node_State renames MState.Node_State;
      LS         : Raft_Leader_Additional_State renames MState.Leader_State;
      New_Commit : TransactionLogIndex_Type;
   begin
      --  Answers to requests of an earlier term say nothing about this one.
      if Res.T /= NS.Current_Term
        or else Res.SID not in LS.Match_Index_Strict'Range
        or else Res.SID = MState.Current_Id
      then
         return;
      end if;

      if Res.Success then
         Raft.Rules.Note_Accepted
           (Reported  => Res.Matching_Index_Strict,
            Log_Upper => Upper_Bound (NS.Log),
            Match     => LS.Match_Index_Strict (Res.SID),
            Next      => LS.Next_Index_Strict (Res.SID));

         New_Commit :=
           Core.New_Leader_Commit
             (NS.Log, Mark (NS), MState.Commit_Index_Strict,
              LS.Match_Index_Strict, MState.Current_Id, NS.Current_Term);
         if New_Commit > MState.Commit_Index_Strict then
            MState.Commit_Index_Strict := New_Commit;
            After_Commit_Advanced (Machine_State.MState);
         end if;
      else
         Core.Back_Up
           (NS.Log, Mark (NS),
            Retry         => Res.Matching_Index_Strict,
            Conflict_Term => Res.Conflict_Term,
            Match         => LS.Match_Index_Strict (Res.SID),
            Next          => LS.Next_Index_Strict (Res.SID));

         if not MState.Snapshot_Send_Active (Res.SID)
           and then
             Follower_Needs_Snapshot (NS, LS.Next_Index_Strict (Res.SID))
         then
            Send_Next_Snapshot_Chunk_To_Follower (Machine_State, Res.SID);
         end if;
      end if;

      Debug_Put_Line
        (Machine_State,
         "[ leader " & Id_Image (MState.Current_Id) & " response from " &
         Res.SID'Image & " Success: " & Res.Success'Image &
         " match: " & LS.Match_Index_Strict (Res.SID)'Image &
         " next: " & LS.Next_Index_Strict (Res.SID)'Image &
         " commit: " & MState.Commit_Index_Strict'Image & "]");
   end Handle_Leader_Append_Entries_Response;

   overriding procedure Handle_Message_Machine_State
     (Machine_State          : in out Raft_State_Machine_Leader;
      M                      : Message_Type'Class;
      New_Raft_State_Machine :    out RaftWishedStateEnum)
   is
   begin
      New_Raft_State_Machine := NO_CHANGES;

      --  messages handled by the leaders

      if M'Tag = Append_Entries_Response'Tag then
         --  stepDown handled before
         declare
            Res : constant Append_Entries_Response :=
              Append_Entries_Response (M);
         begin
            Handle_Leader_Append_Entries_Response (Machine_State, Res);
         end;

      elsif M'Tag = Install_Snapshot_Response'Tag then
         declare
            Res : constant Install_Snapshot_Response :=
              Install_Snapshot_Response (M);
         begin
            if Res.T = Machine_State.MState.Node_State.Current_Term
              and then Res.SID in 1 .. Machine_State.MState.Server_Number
              and then Machine_State.MState.Snapshot_Send_Active (Res.SID)
            then
               Send_Next_Snapshot_Chunk_To_Follower (Machine_State, Res.SID);
            end if;
         end;

      elsif M'Tag = Timer_Timeout'Tag then
         --  heartbeat timeout ?

         if Timer_Timeout (M).Timer_Instance = Heartbeat_Timer then
            --  send heartbeat to all using append rpc

            Debug_Put_Line
              (Machine_State,
               "[heartbeat timer fired, sending AppendEntries]");

            --  restart the heartbeat timer
            Machine_State.Timer_Start
              (Machine_State.MState.all, Heartbeat_Timer);

            -------------------------------------------------------------------

            Handle_Leader_Send_Append_Entries (Machine_State);

            -------------------------------------------------------------------

         end if;

      elsif M'Tag = Request_Send_Command'Tag then
         --  handle send command
         declare
            RSC : constant Request_Send_Command := Request_Send_Command (M);
         begin
            Handle_Leader_Send_Command (Machine_State, RSC);
         end;
      elsif M'Tag = Request_Register_Client'Tag then
         Handle_Register_Client (Machine_State);
      elsif M'Tag = Request_Client_Query'Tag then
         declare
            Query : constant Request_Client_Query := Request_Client_Query (M);
         begin
            Handle_Client_Query (Machine_State, Query);
         end;
      elsif M'Tag = Request_Client_Watchdog'Tag then
         declare
            Watchdog : constant Request_Client_Watchdog :=
              Request_Client_Watchdog (M);
         begin
            Handle_Client_Watchdog (Machine_State, Watchdog);
         end;
      elsif M'Tag = Append_Entries_Request'Tag then
         Handle_AppendEntries_Request
           (Machine_State, Append_Entries_Request (M));
      elsif M'Tag = Install_Snapshot_Request'Tag then
         Handle_InstallSnapshot_Request
           (Machine_State, Install_Snapshot_Request (M));
      else
         --  unsupported message type for leader
         Debug_Put_Line
           (Machine_State,
            "[Unsupported message type for leader on " &
            Id_Image (Machine_State.MState.Current_Id) & "]");
      end if;

   end Handle_Message_Machine_State;

   --  handle an external message on the given machine state
   overriding procedure Handle_Message_Machine_State
     (Machine_State          : in out Raft_State_Machine_Follower;
      M                      : Message_Type'Class;
      New_Raft_State_Machine :    out RaftWishedStateEnum)
   is
   begin
      New_Raft_State_Machine := NO_CHANGES;

      if M'Tag = Timer_Timeout'Tag then
         --  heartbeat timeout ?
         if Timer_Timeout (M).Timer_Instance = Election_Timer then

            --  become candidate
            New_Raft_State_Machine := CANDIDATE;

            return;

         end if;

      elsif M'Tag = Append_Entries_Request'Tag then
         declare
            Req : constant Append_Entries_Request :=
              Append_Entries_Request (M);
         begin
            Handle_AppendEntries_Request (Machine_State, Req);
         end;
         return;
      elsif M'Tag = Install_Snapshot_Request'Tag then
         declare
            Req : constant Install_Snapshot_Request :=
              Install_Snapshot_Request (M);
         begin
            Handle_InstallSnapshot_Request (Machine_State, Req);
         end;
         return;
      elsif M'Tag = Request_Send_Command'Tag then
         declare
            RSC : constant Request_Send_Command := Request_Send_Command (M);
         begin
            Handle_Client_Request_As_Non_Leader
              (Machine_State, RSC.Client_Id, RSC.Serial);
         end;
         return;
      elsif M'Tag = Request_Register_Client'Tag then
         declare
            Known : constant ServerID_Type :=
              Machine_State.MState.Known_Leader_Id;
         begin
            Deliver_Client_Response
              (Machine_State.MState,
               Response_Register_Client'
                 (Client_Id  => NO_CLIENT_ID,
                  Not_Leader => True,
                  Error      => Known = NULL_SERVER,
                  Busy       => False,
                  Leader_Id  => Known));
         end;
         return;
      elsif M'Tag = Request_Client_Query'Tag then
         declare
            Query : constant Request_Client_Query := Request_Client_Query (M);
         begin
            Deliver_Client_Response
              (Machine_State.MState,
               Response_Client_Query'
                 (Success    => False,
                  Not_Leader => True,
                  Leader_Id  => Machine_State.MState.Known_Leader_Id,
                  Client_Id  => Query.Client_Id,
                  Serial     => Query.Serial));
         end;
         return;
      elsif M'Tag = Request_Client_Watchdog'Tag then
         declare
            Watchdog : constant Request_Client_Watchdog :=
              Request_Client_Watchdog (M);
         begin
            Deliver_Client_Response
              (Machine_State.MState,
               Response_Client_Watchdog'
                 (Alive      => False,
                  Not_Leader => True,
                  Error      => Machine_State.MState.Known_Leader_Id = NULL_SERVER,
               Busy       => False,
                  Leader_Id  => Machine_State.MState.Known_Leader_Id,
                  Client_Id  => Watchdog.Client_Id));
         end;
         return;
      elsif M'Tag = Append_Entries_Response'Tag
        or else M'Tag = Request_Vote_Response'Tag
        or else M'Tag = Install_Snapshot_Response'Tag
      then
         --  ignore stale RPC responses after stepping down from leader
         return;
      end if;

      --  unsupported message on state
      Debug_Put_Line
        (Machine_State,
         "[Message unsupported for follower :" &
         Ada.Tags.Expanded_Name (M'Tag) & "]");
      raise Program_Error;

   end Handle_Message_Machine_State;

   procedure Send_Append_Entries_To_Follower
     (Machine_State : in out Raft_State_Machine_Leader;
      Server        : ServerID_Type)
   is
      MState : RaftNodeStruct renames Machine_State.MState.all;
      NS     : Raft_Node_State renames MState.Node_State;
      Plan   : constant Core.Send_Plan :=
        Core.Plan_Send
          (NS.Log, Mark (NS),
           MState.Leader_State.Next_Index_Strict (Server),
           Max_Count => TAddLog_Type'Length);
      AER    : Append_Entries_Request;
   begin
      if Plan.Use_Snapshot then
         Send_Next_Snapshot_Chunk_To_Follower (Machine_State, Server);
         return;
      end if;

      AER.Leader_Term           := NS.Current_Term;
      AER.Leader_ID             := MState.Current_Id;
      AER.Prev_Log_Index_Strict :=
        (if Plan.Prev_Upper = 1 then 1 else Plan.Prev_Upper - 1);
      AER.Prev_Log_Term         := Plan.Prev_Term;
      AER.Entries               := (others => (C => null, T => 0));
      for I in 1 .. TransactionLogIndex_Type'Base (Plan.Count) loop
         AER.Entries (I) := Get (NS.Log, Plan.Prev_Upper + I - 1);
      end loop;
      AER.Entries_Last_Strict   :=
        TransactionLogIndex_Type (Plan.Count + 1);
      AER.Leader_Commit_Strict  := MState.Commit_Index_Strict;

      Debug_Put_Line
        (Machine_State,
         "[ leader " & Id_Image (MState.Current_Id) &
         " replication ] follower " & Server'Image &
         " AppendEntries count=" & Plan.Count'Image &
         " prevLogIndex=" & AER.Prev_Log_Index_Strict'Image &
         " prevLogTerm=" & AER.Prev_Log_Term'Image);

      Machine_State.Sending_Message (MState, Server, AER);
   end Send_Append_Entries_To_Follower;

   procedure Handle_Leader_Send_Append_Entries
     (Machine_State : in out Raft_State_Machine_Leader)
   is
   begin
      for Server in 1 .. Machine_State.MState.Server_Number loop
         if Server /= Machine_State.MState.Current_Id then
            Send_Append_Entries_To_Follower (Machine_State, Server);
         end if;
      end loop;
   end Handle_Leader_Send_Append_Entries;

   procedure Handle_Leader_Send_Command
     (Machine_State : in out Raft_State_Machine_Leader;
      RSC           : Request_Send_Command)
   is
      MState    : RaftNodeStruct renames Machine_State.MState.all;
      NS        : Raft_Node_State renames MState.Node_State;
      Result    : Verdict := New_Command;
      New_Index : TransactionLogIndex_Type;
   begin
      Debug_Put_Line
        (Machine_State,
         "[ leader " & Id_Image (MState.Current_Id) &
         " got a send command from " & Image (RSC.Command) & "]");

      if RSC.Client_Id /= NO_CLIENT_ID then
         Touch (MState.Client_Sessions, RSC.Client_Id, MState.Logical_Epoch);
         Classify
           (MState.Client_Sessions, MState.Pending_Client_Requests,
            RSC.Client_Id, RSC.Serial, Result, New_Index);
      end if;

      if Result = New_Command and then not Core.Accepts_Command (NS.Log)
      then
         Result := No_Room;
      end if;

      case Result is
         when Unknown_Client =>
            Answer_Command
              (Machine_State.MState, RSC.Client_Id, RSC.Serial,
               Error => True);
         when Already_Done =>
            Answer_Command
              (Machine_State.MState, RSC.Client_Id, RSC.Serial,
               Committed => True, Log_Index => New_Index);
         when In_Progress =>
            null;   --  answered when it commits
         when No_Room =>
            Answer_Command
              (Machine_State.MState, RSC.Client_Id, RSC.Serial,
               Busy => True);
         when New_Command =>
            New_Index := Append (NS.Log, (RSC.Command, NS.Current_Term));
            if RSC.Client_Id /= NO_CLIENT_ID then
               Track
                 (MState.Pending_Client_Requests,
                  RSC.Client_Id, RSC.Serial, New_Index, NS.Current_Term);
            end if;
            Handle_Leader_Send_Append_Entries (Machine_State);
      end case;
   end Handle_Leader_Send_Command;

   procedure Handle_Register_Client
     (Machine_State : in out Raft_State_Machine_Leader)
   is
      Assigned_Id : Client_Id_Type;
      Created     : Boolean;
   begin
      Assigned_Id := Machine_State.MState.Next_Client_Id;

      Create
        (Machine_State.MState.Client_Sessions, Assigned_Id,
         Machine_State.MState.Logical_Epoch, Created);
      if not Created then
         --  Session table full: do not burn an id the client cannot use.
         Deliver_Client_Response
           (Machine_State.MState,
            Response_Register_Client'
              (Client_Id  => NO_CLIENT_ID,
               Not_Leader => False,
               Error      => False,
               Busy       => True,
               Leader_Id  => Machine_State.MState.Current_Id));
         return;
      end if;

      Machine_State.MState.Next_Client_Id :=
        Client_Id_Type'Succ (Assigned_Id);

      Deliver_Client_Response
        (Machine_State.MState,
         Response_Register_Client'
           (Client_Id  => Assigned_Id,
            Not_Leader => False,
            Error      => False,
            Busy       => False,
            Leader_Id  => Machine_State.MState.Current_Id));
   end Handle_Register_Client;

   procedure Handle_Client_Query
     (Machine_State : in out Raft_State_Machine_Leader;
      Query         : Request_Client_Query)
   is
   begin
      if Query.Client_Id /= NO_CLIENT_ID then
         Touch
           (Machine_State.MState.Client_Sessions, Query.Client_Id,
            Machine_State.MState.Logical_Epoch);
      end if;

      --  Linearizable read-only queries (book §6.4) are not implemented yet.
      Deliver_Client_Response
        (Machine_State.MState,
         Response_Client_Query'
           (Success    => False,
            Not_Leader => False,
            Leader_Id  => Machine_State.MState.Current_Id,
            Client_Id  => Query.Client_Id,
            Serial     => Query.Serial));
   end Handle_Client_Query;

   procedure Handle_Client_Watchdog
     (Machine_State : in out Raft_State_Machine_Leader;
      Watchdog      : Request_Client_Watchdog)
   is
      Session_Idx : constant Natural :=
        Find (Machine_State.MState.Client_Sessions, Watchdog.Client_Id);
   begin
      if Watchdog.Client_Id = NO_CLIENT_ID or else Session_Idx = 0 then
         Deliver_Client_Response
           (Machine_State.MState,
            Response_Client_Watchdog'
              (Alive      => False,
               Not_Leader => False,
               Error      => True,
               Busy       => False,
               Leader_Id  => Machine_State.MState.Current_Id,
               Client_Id  => Watchdog.Client_Id));
         return;
      end if;

      Touch
           (Machine_State.MState.Client_Sessions, Watchdog.Client_Id,
            Machine_State.MState.Logical_Epoch);

      Deliver_Client_Response
        (Machine_State.MState,
         Response_Client_Watchdog'
           (Alive      => True,
            Not_Leader => False,
            Error      => False,
               Busy       => False,
            Leader_Id  => Machine_State.MState.Current_Id,
            Client_Id  => Watchdog.Client_Id));
   end Handle_Client_Watchdog;

   procedure Advance_Logical_Epoch (Node : Raft_Node_Access) is
   begin
      if Node = null then
         return;
      end if;

      if Node.State.Logical_Epoch < Natural'Last then
         Node.State.Logical_Epoch := Node.State.Logical_Epoch + 1;
      end if;
   end Advance_Logical_Epoch;

   procedure Expire_Inactive_Client_Sessions
     (Node : Raft_Node_Access; Inactivity_Epochs : Natural)
   is
   begin
      if Node /= null and then Inactivity_Epochs > 0 then
         Expire
           (Node.State.Client_Sessions, Node.State.Pending_Client_Requests,
            Node.State.Logical_Epoch, Inactivity_Epochs);
      end if;
   end Expire_Inactive_Client_Sessions;

   function Client_Session_Active
     (Node : Raft_Node_Access; Client_Id : Client_Id_Type) return Boolean
   is
   begin
      if Node = null or else Client_Id = NO_CLIENT_ID then
         return False;
      end if;

      return Has_Session (Node.State.Client_Sessions, Client_Id);
   end Client_Session_Active;

end Raft.Node;
