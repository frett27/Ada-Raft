--  Raft safety decisions as pure, proved functions. Raft.Node gathers the
--  inputs from its state and applies the results.
package Raft.Rules with SPARK_Mode => On is

   --  One flag per server; index 1 .. cluster size.
   type Server_Flags is array (ServerID_Type range <>) of Boolean;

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
   --  Votes (§5.2, §5.4.1)
   ------------------------------------------------------------------

   function Is_Up_To_Date
     (Candidate_Term  : Term_Type;
      Candidate_Index : TransactionLogIndex_Type;
      Voter_Term      : Term_Type;
      Voter_Index     : TransactionLogIndex_Type) return Boolean
   is (Candidate_Term > Voter_Term
       or else (Candidate_Term = Voter_Term
                and then Candidate_Index >= Voter_Index))
     with Global => null;

   --  Never two candidates in one term, never a stale term or log.
   function May_Grant_Vote
     (Request_Term : Term_Type;
      Current_Term : Term_Type;
      Voted_For    : ServerID_Type;
      Candidate    : ServerID_Type;
      Up_To_Date   : Boolean) return Boolean
     with Global => null,
          Post   =>
            (if May_Grant_Vote'Result
             then Request_Term >= Current_Term
                  and then Up_To_Date
                  and then Voted_For in NULL_SERVER | Candidate);

   ------------------------------------------------------------------
   --  Commit index (§5.3, §5.4.2). Commit bounds are exclusive.
   ------------------------------------------------------------------

   --  Holds (S): S is known to store the entry at Commit, below an entry of
   --  the current term.
   function Leader_Commit
     (Commit    : TransactionLogIndex_Type;
      Log_Upper : TransactionLogIndex_Type;
      Holds     : Server_Flags;
      Self      : ServerID_Type) return TransactionLogIndex_Type
     with Global => null,
          Pre    => Is_Cluster (Holds, Self),
          Post   =>
            Leader_Commit'Result >= Commit
            and then
              (if Leader_Commit'Result > Commit
               then Leader_Commit'Result = Commit + 1
                    and then Leader_Commit'Result <= Log_Upper
                    and then Has_Majority (Holds, Self));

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

end Raft.Rules;
