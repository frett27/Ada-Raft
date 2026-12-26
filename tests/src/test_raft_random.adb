with Ada.Containers.Indefinite_Vectors;
with Ada.Containers.Vectors;
with Ada.Numerics.Discrete_Random;
with Ada.Streams;        use Ada.Streams;
with AUnit.Assertions;   use AUnit.Assertions;
with Communication;      use Communication;
with Raft;               use Raft;
with Raft.Messages;      use Raft.Messages;
with Raft.Node;          use Raft.Node;
with Raft.Snapshot;      use Raft.Snapshot;
with Raft.State_Machine; use Raft.State_Machine;
with Test_Banners;
with Test_Raft;

package body Test_Raft_Random is

   Suite_Name : constant String := "Raft Random Tests";

   MAX_NODES : constant := 5;
   STEPS     : constant := 6_000;
   SEEDS     : constant := 60;

   subtype Node_Id is ServerID_Type range 1 .. MAX_NODES;

   --  Digest of every command applied so far, in order. Its snapshot spans
   --  several chunks.
   type Digest is mod 2**32;
   SNAPSHOT_SIZE : constant := 1_200;

   type Digest_State is new Application_State with record
      Value : Digest := 1;
   end record;
   overriding procedure Apply_Command
     (State : in out Digest_State; Cmd : Command_Type);
   overriding procedure Save_Snapshot
     (State  : Digest_State;
      Data   : in out Snapshot_Blob;
      Offset : Natural;
      Length : out Snapshot_Length);
   overriding procedure Restore_Snapshot
     (State  : in out Digest_State;
      Data   : Snapshot_Blob;
      Offset : Natural;
      Length : Snapshot_Length);
   overriding function Image (State : Digest_State) return String is
     (State.Value'Image);

   overriding procedure Apply_Command
     (State : in out Digest_State; Cmd : Command_Type) is
   begin
      State.Value :=
        State.Value * 31
        + Digest'Mod (Test_Raft.Test_Command (Cmd.all).Value);
   end Apply_Command;

   overriding procedure Save_Snapshot
     (State  : Digest_State;
      Data   : in out Snapshot_Blob;
      Offset : Natural;
      Length : out Snapshot_Length) is
   begin
      --  First and last bytes matter: a lost chunk changes the value.
      for I in 0 .. 3 loop
         Data (Offset + (if I < 2 then I else SNAPSHOT_SIZE - 4 + I)) :=
           Stream_Element ((State.Value / 256**I) mod 256);
      end loop;
      Length := SNAPSHOT_SIZE;
   end Save_Snapshot;

   overriding procedure Restore_Snapshot
     (State  : in out Digest_State;
      Data   : Snapshot_Blob;
      Offset : Natural;
      Length : Snapshot_Length)
   is
      pragma Unreferenced (Length);
   begin
      State.Value := 0;
      for I in 0 .. 3 loop
         State.Value :=
           State.Value
           + Digest
               (Data (Offset + (if I < 2 then I else SNAPSHOT_SIZE - 4 + I)))
             * 256**I;
      end loop;
   end Restore_Snapshot;

   ------------------------------------------------------------------
   --  Network
   ------------------------------------------------------------------

   package Messages is new Ada.Containers.Indefinite_Vectors
     (Positive, Message_Type'Class);
   type Route is record
      From, To : ServerID_Type;
   end record;
   package Routes is new Ada.Containers.Vectors (Positive, Route);

   Net_Messages : Messages.Vector;
   Net_Routes   : Routes.Vector;

   procedure Send
     (RSS : in out RaftNodeStruct;
      To  : ServerID_Type;
      M   : Message_Type'Class) is
   begin
      Net_Messages.Append (M);
      Net_Routes.Append (Route'(RSS.Current_Id, To));
   end Send;

   procedure Ignore_Timer
     (RSS : in out RaftNodeStruct; Timer_Instance : Timer_Type) is null;

   ------------------------------------------------------------------
   --  One run
   ------------------------------------------------------------------

   subtype Roll is Natural range 0 .. 999;
   package Random is new Ada.Numerics.Discrete_Random (Roll);
   Gen : Random.Generator;

   function Pick (Bound : Positive) return Positive is
     ((Random.Random (Gen) * 1_000 + Random.Random (Gen)) mod Bound + 1);

   MAX_TERMS   : constant := 5_000;
   MAX_ENTRIES : constant := 10_000;

   Nodes   : array (Node_Id) of Raft_Node_Access;
   Apps    : array (Node_Id) of Application_State_Access;
   Commits : array (Node_Id) of TransactionLogIndex_Type;
   Leaders : array (Term_Type range 0 .. MAX_TERMS) of ServerID_Type;
   Known   : array (TransactionLogIndex_Type range 1 .. MAX_ENTRIES) of
     Boolean;
   Digests : array (TransactionLogIndex_Type range 1 .. MAX_ENTRIES) of
     Digest;
   Votes   : array (Node_Id) of ServerID_Type;
   Terms   : array (Node_Id) of Term_Type;

   procedure Check (N : ServerID_Type; Where : String) is
   begin
      for I in 1 .. N loop
         declare
            S  : RaftNodeStruct renames Nodes (I).State;
            At_Position : constant TransactionLogIndex_Type :=
              S.Last_Applied_Strict;
            Value : constant Digest := Digest_State (Apps (I).all).Value;
            Who   : constant String := " node" & I'Image & " " & Where;
         begin
            Assert (S.Node_State.Current_Term >= Terms (I),
                    "the term went back," & Who);
            Assert
              (S.Node_State.Current_Term > Terms (I)
               or else Votes (I) = NULL_SERVER
               or else S.Node_State.Voted_For = Votes (I),
               "vote changed within a term," & Who);
            Terms (I) := S.Node_State.Current_Term;
            Votes (I) := S.Node_State.Voted_For;

            if S.Current_Raft_State = LEADER then
               Assert
                 (Leaders (Terms (I)) in NULL_SERVER | I,
                  "two leaders in term" & Terms (I)'Image & Who);
               Leaders (Terms (I)) := I;
            end if;

            Assert (S.Commit_Index_Strict >= Commits (I),
                    "the commit index went back," & Who);
            Commits (I) := S.Commit_Index_Strict;

            if Known (At_Position) then
               Assert
                 (Digests (At_Position) = Value,
                  "different commands applied up to"
                  & At_Position'Image & Who);
            else
               Known (At_Position)   := True;
               Digests (At_Position) := Value;
            end if;
         end;
      end loop;
   end Check;

   procedure Run (N : ServerID_Type; Seed : Integer; Applied : out Natural) is
      Cut      : array (Node_Id) of Boolean := (others => False);
      Commands : Natural := 0;

      procedure Fire (I : ServerID_Type; Timer : Timer_Type) is
      begin
         Handle_Message
           (Nodes (I), Timer_Timeout'(Message_Type with
              Timer_Instance => Timer));
      end Fire;

      procedure Command (I : ServerID_Type) is
      begin
         Commands := Commands + 1;
         Handle_Message
           (Nodes (I),
            Request_Send_Command'
              (Command   => new Test_Raft.Test_Command'(Value => Commands),
               Client_Id => NO_CLIENT_ID,
               Serial    => 0));
      end Command;

      procedure Deliver (K : Positive; Remove : Boolean) is
         M : constant Message_Type'Class := Net_Messages (K);
         R : constant Route := Net_Routes (K);
      begin
         if Remove then
            Net_Messages.Swap (K, Net_Messages.Last_Index);
            Net_Messages.Delete_Last;
            Net_Routes.Swap (K, Net_Routes.Last_Index);
            Net_Routes.Delete_Last;
         end if;
         if not Cut (R.From) and then not Cut (R.To) then
            Handle_Message (Nodes (R.To), M);
         end if;
      end Deliver;

      Where : constant String := "(seed" & Seed'Image & ")";
      Dice  : Roll;
      Top   : TransactionLogIndex_Type := 1;
   begin
      Random.Reset (Gen, Seed);
      Net_Messages.Clear;
      Net_Routes.Clear;
      Commits := (others => 1);
      Leaders := (others => NULL_SERVER);
      Known   := (others => False);
      Votes   := (others => NULL_SERVER);
      Terms   := (others => 0);
      for I in 1 .. N loop
         Apps (I) := new Digest_State;
         Create_Machine
           (Nodes (I), I, N, Ignore_Timer'Access, Ignore_Timer'Access,
            Send'Access, Apps (I));
      end loop;

      for Step in 1 .. STEPS loop
         Dice := Random.Random (Gen);
         case Dice is
            when 0 .. 6 =>
               Fire (ServerID_Type (Pick (Positive (N))), Election_Timer);
            when 7 .. 160 =>
               for I in 1 .. N loop
                  if Nodes (I).State.Current_Raft_State = LEADER then
                     Fire (I, Heartbeat_Timer);
                  end if;
               end loop;
            when 161 .. 260 =>
               for I in 1 .. N loop
                  if Nodes (I).State.Current_Raft_State = LEADER then
                     Command (I);
                  end if;
               end loop;
            when 261 .. 264 =>
               Cut := (others => False);
               for K in 1 .. (Natural (N) - 1) / 2 loop
                  Cut (ServerID_Type (Pick (Positive (N)))) := True;
               end loop;
            when 265 .. 272 =>
               Cut := (others => False);
            when others =>
               if not Net_Messages.Is_Empty then
                  declare
                     --  mostly in order, sometimes any message in flight
                     K : constant Positive :=
                       (if Dice < 700 then 1
                        else Pick (Positive (Net_Messages.Length)));
                  begin
                     case Pick (20) is
                        when 1 =>            --  lost
                           Net_Messages.Delete (K);
                           Net_Routes.Delete (K);
                        when 2 =>            --  delivered, and once more later
                           Deliver (K, Remove => False);
                        when others =>
                           Deliver (K, Remove => True);
                     end case;
                  end;
               end if;
         end case;
         Check (N, Where & " step" & Step'Image);
      end loop;

      --  Network repaired: everyone must end up with the same state.
      Net_Messages.Clear;
      Net_Routes.Clear;
      Cut := (others => False);
      for Round in 1 .. 200 loop
         declare
            Has_Leader : Boolean := False;
         begin
            for I in 1 .. N loop
               if Nodes (I).State.Current_Raft_State = LEADER then
                  Has_Leader := True;
                  if Round = 100 then
                     Command (I);
                  end if;
                  Fire (I, Heartbeat_Timer);
               end if;
            end loop;
            if not Has_Leader then
               Fire (ServerID_Type (Pick (Positive (N))), Election_Timer);
            end if;
            while not Net_Messages.Is_Empty loop
               Deliver (1, Remove => True);
               Check (N, Where & " after repair");
            end loop;
         end;
      end loop;

      for I in 1 .. N loop
         Top := TransactionLogIndex_Type'Max (Top, Commits (I));
      end loop;
      for I in 1 .. N loop
         Assert
           (Commits (I) = Top,
            "node" & I'Image & " did not catch up:" & Commits (I)'Image
            & " of" & Top'Image & " " & Where);
      end loop;
      Applied := Natural (Top) - 1;
   end Run;

   procedure Run_Seeds (N : ServerID_Type) is
      Threshold : constant Natural := Get_Compact_Threshold;
      Retention : constant Natural := Get_Compact_Log_Retention;
      Applied   : Natural;
      Total     : Natural := 0;
   begin
      for Seed in 1 .. SEEDS loop
         Set_Compact_Threshold (5 + (Seed mod 3) * 20);
         Set_Compact_Log_Retention ((Seed mod 4) * 4);
         Run (N, Seed, Applied);
         Total := Total + Applied;
      end loop;
      Set_Compact_Threshold (Threshold);
      Set_Compact_Log_Retention (Retention);
      Assert
        (Total > 20 * SEEDS,
         "runs must commit commands, only" & Total'Image);
   exception
      when others =>
         Set_Compact_Threshold (Threshold);
         Set_Compact_Log_Retention (Retention);
         raise;
   end Run_Seeds;

   procedure Test_Three_Nodes (T : in out Test_Cases.Test_Case'Class) is
   begin
      Test_Banners.Begin_Test (Suite_Name, "Three nodes, bad network");
      Run_Seeds (3);
   end Test_Three_Nodes;

   procedure Test_Four_Nodes (T : in out Test_Cases.Test_Case'Class) is
   begin
      Test_Banners.Begin_Test (Suite_Name, "Four nodes, bad network");
      Run_Seeds (4);
   end Test_Four_Nodes;

   procedure Test_Five_Nodes (T : in out Test_Cases.Test_Case'Class) is
   begin
      Test_Banners.Begin_Test (Suite_Name, "Five nodes, bad network");
      Run_Seeds (5);
   end Test_Five_Nodes;

   overriding procedure Register_Tests (T : in out Raft_Random_Tests) is
      use AUnit.Test_Cases.Registration;
   begin
      Register_Routine
        (T, Test_Three_Nodes'Access, "Three nodes, bad network");
      Register_Routine
        (T, Test_Four_Nodes'Access, "Four nodes, bad network");
      Register_Routine
        (T, Test_Five_Nodes'Access, "Five nodes, bad network");
   end Register_Tests;

   overriding function Name (T : Raft_Random_Tests) return Message_String is
     (Format (Suite_Name));

end Test_Raft_Random;
