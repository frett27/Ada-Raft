with Raft.Bounded_Log;
with Raft.Rules; use Raft.Rules;

--  Every operation Raft performs on the replicated log, on both sides of
--  AppendEntries, plus compaction and snapshot installation.
--
--  Generic over the log element: Raft.Log_Storage instantiates it with command
--  pointers for execution, Raft.Log_Proof with plain values for the prover.
--
--  Message contents are never trusted: values coming from the network have no
--  precondition other than the bounds of the array they sit in.
generic
   type Element_Type is private;
   type Batch is
     array (TransactionLogIndex_Type range <>) of Element_Type;
   with function Term_Of (E : Element_Type) return Term_Type;
   with package Logs is new Raft.Bounded_Log
     (Element_Type => Element_Type, others => <>);
package Raft.Log_Core with SPARK_Mode => On is

   use Logs;

   subtype Index is TransactionLogIndex_Type;

   --  Far below overflow; a log with two billion entries is refused.
   MAX_UPPER : constant Index := Index'Last - 10_000;

   ------------------------------------------------------------------
   --  Invariant of a node: snapshot, then log, then commit index
   ------------------------------------------------------------------

   function Valid (L : Log_Type; S : Snapshot_Mark) return Boolean is
     (Is_Valid (L)
      and then Is_Valid (S)
      and then L.Base <= Upper (S)
      and then Upper (S) <= L.Upper)
     with Global => null;

   function Valid
     (L : Log_Type; S : Snapshot_Mark; Commit : Index) return Boolean
   is (Valid (L, S) and then Commit in Upper (S) .. L.Upper)
     with Global => null;

   ------------------------------------------------------------------
   --  Term of the entry just before a position
   ------------------------------------------------------------------

   function Knows_Term_Before
     (L : Log_Type; S : Snapshot_Mark; Position : Index) return Boolean
   is (Position = 1
       or else (S.Exists and then Position - 1 = S.Index)
       or else Contains (L, Position - 1))
     with Global => null;

   --  0 when there is no entry before Position. Real terms start at 1.
   function Term_Before
     (L : Log_Type; S : Snapshot_Mark; Position : Index) return Term_Type
   is (if Position = 1 then 0
       elsif S.Exists and then Position - 1 = S.Index then S.Term
       else Term_Of (Get (L, Position - 1)))
     with Global => null,
          Pre    =>
            Is_Valid (L) and then Knows_Term_Before (L, S, Position);

   --  Term of the last entry, for elections; 0 for an empty log.
   function Last_Term (L : Log_Type; S : Snapshot_Mark) return Term_Type is
     (Term_Before (L, S, L.Upper))
     with Global => null,
          Pre    => Valid (L, S);

   ------------------------------------------------------------------
   --  Follower: AppendEntries (§5.3)
   ------------------------------------------------------------------

   type Append_Result is record
      Accepted      : Boolean;
      --  Accepted: end of the prefix now known to match the leader's log.
      --  Refused: position the leader should try next.
      Position      : Index;
      --  Refused because of this term just before the leader's position.
      Conflict_Term : Term_Type;
   end record;

   --  Prev_Upper and Prev_Term: where the entries go, and the term of the
   --  entry before. Entries (1 .. Count) are stored in order; those that do
   --  not fit in the physical log are left for a later message.
   procedure Append_Entries
     (L             : in out Log_Type;
      S             : Snapshot_Mark;
      Commit        : in out Index;
      Prev_Upper    : Index;
      Prev_Term     : Term_Type;
      Entries       : Batch;
      Count         : Natural;
      Leader_Commit : Index;
      Result        : out Append_Result)
     with Global => null,
          Pre  =>
            Valid (L, S, Commit)
            and then Entries'First = 1
            and then Entries'Last in 1 .. 1_000
            and then Count <= Natural (Entries'Last),
          Post =>
            Valid (L, S, Commit)
            and then L.Base = L.Base'Old
            and then Commit >= Commit'Old
            --  a committed entry is never removed nor altered
            and then
              (for all I in Index =>
                 (if I >= L.Base and then I < Commit'Old
                  then Get (L, I) = Get (L'Old, I)))
            --  a refused request changes nothing
            and then
              (if not Result.Accepted
               then L = L'Old
                    and then Commit = Commit'Old
                    and then Result.Position in Commit .. L.Upper)
            --  an accepted one means the logs agree up to Position
            and then
              (if Result.Accepted
               then Result.Position in Prev_Upper .. L.Upper
                    and then
                      Natural (Result.Position) - Natural (Prev_Upper)
                        <= Count
                    and then Knows_Term_Before (L'Old, S, Prev_Upper)
                    and then Term_Before (L'Old, S, Prev_Upper) = Prev_Term
                    and then
                      (for all K in Entries'Range =>
                         (if K <= Result.Position - Prev_Upper
                          then Term_Of (Get (L, Prev_Upper + K - 1))
                               = Term_Of (Entries (K))))
                    and then
                      Commit <= Index'Max (Commit'Old, Result.Position));

   ------------------------------------------------------------------
   --  Leader: what to send, how to back up, when to commit
   ------------------------------------------------------------------

   type Send_Plan is record
      --  The entries needed are compacted away: send the snapshot.
      Use_Snapshot : Boolean;
      Prev_Upper   : Index;
      Prev_Term    : Term_Type;
      Count        : Natural;
   end record;

   function Plan_Send
     (L         : Log_Type;
      S         : Snapshot_Mark;
      Next      : Index;
      Max_Count : Positive) return Send_Plan
     with Global => null,
          Pre  => Valid (L, S),
          Post =>
            (if Plan_Send'Result.Use_Snapshot
             then S.Exists
             else Plan_Send'Result.Prev_Upper = Index'Min (Next, L.Upper)
                  and then
                    Knows_Term_Before (L, S, Plan_Send'Result.Prev_Upper)
                  and then
                    Plan_Send'Result.Prev_Term =
                      Term_Before (L, S, Plan_Send'Result.Prev_Upper)
                  and then Plan_Send'Result.Prev_Upper >= L.Base
                  and then Plan_Send'Result.Count <= Max_Count
                  and then
                    Plan_Send'Result.Count <=
                      Natural (L.Upper)
                      - Natural (Plan_Send'Result.Prev_Upper));

   --  A follower refused: choose the next position to try. Always moves
   --  strictly back when the follower asked for an earlier position, so the
   --  search ends. Match only goes down: a follower that lost its log is no
   --  longer counted.
   procedure Back_Up
     (L             : Log_Type;
      S             : Snapshot_Mark;
      Retry         : Index;
      Conflict_Term : Term_Type;
      Match         : in out Index;
      Next          : in out Index)
     with Global => null,
          Pre  => Valid (L, S),
          Post =>
            Next <= L.Upper
            and then Match = Index'Min (Match'Old, Retry)
            and then (if Retry < Next'Old then Next < Next'Old);

   --  Servers known to hold the prefix below Position.
   function Holders
     (Match : Index_Array; Position : Index) return Server_Flags
     with Global => null,
          Pre  => Match'First = 1,
          Post =>
            Holders'Result'First = 1
            and then Holders'Result'Last = Match'Last
            and then
              (for all S in Match'Range =>
                 Holders'Result (S) = (Match (S) >= Position));

   --  Highest position that a majority holds and that ends with an entry of
   --  the current term (§5.4.2).
   function New_Leader_Commit
     (L            : Log_Type;
      S            : Snapshot_Mark;
      Commit       : Index;
      Match        : Index_Array;
      Self         : ServerID_Type;
      Current_Term : Term_Type) return Index
     with Global => null,
          Pre  =>
            Valid (L, S, Commit)
            and then Match'First = 1
            and then Self in Match'Range,
          Post =>
            New_Leader_Commit'Result in Commit .. L.Upper
            and then
              (if New_Leader_Commit'Result > Commit
               then
                 Knows_Term_Before (L, S, New_Leader_Commit'Result)
                 and then
                   Term_Before (L, S, New_Leader_Commit'Result) = Current_Term
                 and then
                   Has_Majority
                     (Holders (Match, New_Leader_Commit'Result), Self));

   ------------------------------------------------------------------
   --  Compaction and snapshots (§7)
   ------------------------------------------------------------------

   --  Slots that client commands cannot use. A new leader needs one for an
   --  empty entry of its own term: without it, a log full of entries of older
   --  terms could never be committed (§5.4.2), nor compacted.
   LEADER_RESERVE : constant := 10;

   function Accepts_Command (L : Log_Type) return Boolean is
     (Count (L) < Capacity - LEADER_RESERVE)
     with Global => null,
          Pre    => Is_Valid (L);

   --  Threshold entries were applied since the last snapshot, or the physical
   --  log is about to refuse commands.
   function Should_Compact
     (L         : Log_Type;
      S         : Snapshot_Mark;
      Applied   : Index;
      Threshold : Natural) return Boolean
   is (Applied > Upper (S)
       and then
         (Natural (Applied) - Natural (Upper (S)) >= Threshold
          or else Count (L) >= Capacity - LEADER_RESERVE - 1))
     with Global => null,
          Pre    => Valid (L, S);

   --  The snapshot covers the applied entries and nothing else. Retention:
   --  how many of them to keep in the log for followers that lag.
   procedure Compact
     (L         : in out Log_Type;
      S         : in out Snapshot_Mark;
      Applied   : Index;
      Retention : Natural)
     with Global => null,
          Pre  =>
            Valid (L, S)
            and then Applied > Upper (S)
            and then Applied <= L.Upper,
          Post =>
            Valid (L, S)
            and then S.Exists
            and then Upper (S) = Applied
            and then S.Term = Term_Before (L'Old, S'Old, Applied)
            and then L.Upper = L.Upper'Old
            --  entries after the snapshot are all kept
            and then
              (for all I in Index =>
                 (if I >= Applied and then I < L.Upper
                  then Contains (L, I)
                       and then Get (L, I) = Get (L'Old, I)));

   --  Installed is False when the snapshot brings nothing new.
   procedure Install_Snapshot
     (L         : in out Log_Type;
      S         : in out Snapshot_Mark;
      Commit    : in out Index;
      Last      : Index;
      Last_Term : Term_Type;
      Retention : Natural;
      Installed : out Boolean)
     with Global => null,
          Pre  => Valid (L, S, Commit),
          Post =>
            Valid (L, S, Commit)
            and then
              (if Installed
               then Commit > Commit'Old
                    and then S = (True, Last, Last_Term)
                    and then Commit = Upper (S)
               else L = L'Old
                    and then S = S'Old
                    and then Commit = Commit'Old);

end Raft.Log_Core;
