--  Raft safety decisions that do not depend on the log contents: majorities,
--  terms, votes and follower progress. Raft.Node gathers the inputs from its
--  state and messages, and applies the results.
--
--  Log positions are exclusive upper bounds ("the prefix below Upper"), so
--  that 1 means "nothing" and an empty log differs from one with an entry.
package Raft.Rules with SPARK_Mode => On is

   --  One flag per server; index 1 .. cluster size.
   type Server_Flags is array (ServerID_Type range <>) of Boolean;

   --  One log position per server.
   type Index_Array is
     array (ServerID_Type range <>) of TransactionLogIndex_Type;

   function Is_Cluster (F : Server_Flags; Self : ServerID_Type) return Boolean
   is (F'First = 1 and then Self in F'Range)
     with Global => null;

   ------------------------------------------------------------------
   --  Majorities (§5.2, §5.3)
   ------------------------------------------------------------------

   --  The local server always supports its own election / log entry.
   function Supports
     (F : Server_Flags; Self, S : ServerID_Type) return Boolean
   is (S = Self or else F (S))
     with Global => null,
          Pre    => S in F'Range;

   --  Number of supporting servers in 1 .. Up_To.
   function Support_Count
     (F : Server_Flags; Self, Up_To : ServerID_Type) return Natural
   is (if Up_To = 0 then 0
       else Support_Count (F, Self, Up_To - 1)
            + (if Supports (F, Self, Up_To) then 1 else 0))
     with Ghost,
          Global => null,
          Pre    => Is_Cluster (F, Self) and then Up_To <= F'Last,
          Post   => Support_Count'Result <= Natural (Up_To),
          Subprogram_Variant => (Decreases => Up_To);

   --  Strictly more than half of the cluster, for odd and even sizes.
   function Has_Majority
     (F : Server_Flags; Self : ServerID_Type) return Boolean
     with Global => null,
          Pre    => Is_Cluster (F, Self),
          Post   =>
            Has_Majority'Result =
              (Support_Count (F, Self, F'Last) > Natural (F'Last) / 2);

   --  Any two majorities share a server. This is why a term cannot have two
   --  leaders and why a new leader has seen every committed entry.
   procedure Lemma_Majorities_Intersect
     (A : Server_Flags; Self_A : ServerID_Type;
      B : Server_Flags; Self_B : ServerID_Type)
     with Ghost,
          Global => null,
          Pre    =>
            Is_Cluster (A, Self_A)
            and then Is_Cluster (B, Self_B)
            and then A'Last = B'Last
            and then Has_Majority (A, Self_A)
            and then Has_Majority (B, Self_B),
          Post   =>
            (for some S in A'Range =>
               Supports (A, Self_A, S) and then Supports (B, Self_B, S));

   ------------------------------------------------------------------
   --  Terms (§5.1)
   ------------------------------------------------------------------

   --  Every term seen in a message goes through here. The vote is forgotten
   --  only when the term grows, never when a server merely steps down.
   procedure Observe_Term
     (Seen      : Term_Type;
      Current   : in out Term_Type;
      Voted_For : in out ServerID_Type;
      Is_Newer  : out Boolean)
     with Global => null,
          Post   =>
            Current = Term_Type'Max (Current'Old, Seen)
            and then Is_Newer = (Current > Current'Old)
            and then
              Voted_For = (if Is_Newer then NULL_SERVER else Voted_For'Old);

   --  Started is False when the term cannot grow any more.
   procedure Begin_Candidacy
     (Self      : ServerID_Type;
      Current   : in out Term_Type;
      Voted_For : in out ServerID_Type;
      Started   : out Boolean)
     with Global => null,
          Post   =>
            (if Started
             then Current > Current'Old and then Voted_For = Self
             else Current = Current'Old and then Voted_For = Voted_For'Old);

   ------------------------------------------------------------------
   --  Votes (§5.2, §5.4.1)
   ------------------------------------------------------------------

   --  An empty log has last term 0 and Upper = 1, which loses against any
   --  log that has an entry.
   function Is_Up_To_Date
     (Candidate_Term  : Term_Type;
      Candidate_Index : TransactionLogIndex_Type;
      Voter_Term      : Term_Type;
      Voter_Index     : TransactionLogIndex_Type) return Boolean
   is (Candidate_Term > Voter_Term
       or else (Candidate_Term = Voter_Term
                and then Candidate_Index >= Voter_Index))
     with Global => null;

   --  At most one candidate per term, never a stale term or log.
   procedure Decide_Vote
     (Request_Term : Term_Type;
      Candidate    : ServerID_Type;
      Up_To_Date   : Boolean;
      Current_Term : Term_Type;
      Voted_For    : in out ServerID_Type;
      Granted      : out Boolean)
     with Global => null,
          Post   =>
            Granted =
              (Request_Term = Current_Term
               and then Up_To_Date
               and then Candidate /= NULL_SERVER
               and then Voted_For'Old in NULL_SERVER | Candidate)
            and then
              Voted_For = (if Granted then Candidate else Voted_For'Old);

   --  Counts a vote only if it was given in the current term.
   procedure Record_Vote
     (Votes         : in out Server_Flags;
      From          : ServerID_Type;
      Vote_Granted  : Boolean;
      Response_Term : Term_Type;
      Current_Term  : Term_Type)
     with Global => null,
          Post   =>
            (for all S in Votes'Range =>
               Votes (S) =
                 (Votes'Old (S)
                  or else (S = From
                           and then Vote_Granted
                           and then Response_Term = Current_Term)));

   ------------------------------------------------------------------
   --  Commit index and follower progress (§5.3)
   ------------------------------------------------------------------

   --  Known_Upper: end of the log prefix known to match the leader's.
   function Follower_Commit
     (Commit        : TransactionLogIndex_Type;
      Leader_Commit : TransactionLogIndex_Type;
      Known_Upper   : TransactionLogIndex_Type)
      return TransactionLogIndex_Type
     with Global => null,
          Post   =>
            --  never goes backwards
            Follower_Commit'Result >= Commit
            --  never beyond what the leader committed and we hold
            and then
              (if Follower_Commit'Result > Commit
               then Follower_Commit'Result <= Leader_Commit
                    and then Follower_Commit'Result <= Known_Upper);

   --  Leader side: a follower of the current term confirmed it holds the
   --  prefix below Reported.
   procedure Note_Accepted
     (Reported  : TransactionLogIndex_Type;
      Log_Upper : TransactionLogIndex_Type;
      Match     : in out TransactionLogIndex_Type;
      Next      : in out TransactionLogIndex_Type)
     with Global => null,
          Post   =>
            Match =
              (if Reported <= Log_Upper
               then TransactionLogIndex_Type'Max (Match'Old, Reported)
               else Match'Old)
            and then
              Next = (if Reported <= Log_Upper then Match else Next'Old);

   ------------------------------------------------------------------
   --  Snapshots (§7)
   ------------------------------------------------------------------

   --  Last entry covered by the snapshot of a node.
   type Snapshot_Mark is record
      Exists : Boolean                  := False;
      Index  : TransactionLogIndex_Type := TransactionLogIndex_Type'First;
      Term   : Term_Type                := 0;
   end record;

   function Is_Valid (S : Snapshot_Mark) return Boolean is
     (S.Index < TransactionLogIndex_Type'Last)
     with Global => null;

   function Upper (S : Snapshot_Mark) return TransactionLogIndex_Type is
     (if S.Exists then S.Index + 1 else TransactionLogIndex_Type'First)
     with Global => null,
          Pre    => Is_Valid (S);

end Raft.Rules;
