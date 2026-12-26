package body Raft.Rules with SPARK_Mode => On is

   function Has_Majority
     (F : Server_Flags; Self : ServerID_Type) return Boolean
   is
      Count : Natural := 0;
   begin
      for S in F'Range loop
         if Supports (F, Self, S) then
            Count := Count + 1;
         end if;

         pragma Loop_Invariant (Count = Support_Count (F, Self, S));
      end loop;

      return Count > Natural (F'Last) / 2;
   end Has_Majority;

   procedure Lemma_Majorities_Intersect
     (A : Server_Flags; Self_A : ServerID_Type;
      B : Server_Flags; Self_B : ServerID_Type)
   is
   begin
      for S in A'Range loop
         if Supports (A, Self_A, S) and then Supports (B, Self_B, S) then
            return;
         end if;

         --  No shared server so far: the two counts fit side by side.
         pragma Loop_Invariant
           (Support_Count (A, Self_A, S)
            <= Natural (S) - Support_Count (B, Self_B, S));
      end loop;

      --  Two disjoint majorities would need more servers than there are.
      pragma Assert (False);
   end Lemma_Majorities_Intersect;

   procedure Observe_Term
     (Seen      : Term_Type;
      Current   : in out Term_Type;
      Voted_For : in out ServerID_Type;
      Is_Newer  : out Boolean) is
   begin
      Is_Newer := Seen > Current;
      if Is_Newer then
         Current   := Seen;
         Voted_For := NULL_SERVER;
      end if;
   end Observe_Term;

   procedure Begin_Candidacy
     (Self      : ServerID_Type;
      Current   : in out Term_Type;
      Voted_For : in out ServerID_Type;
      Started   : out Boolean) is
   begin
      Started := Current < Term_Type'Last;
      if Started then
         Current   := Current + 1;
         Voted_For := Self;
      end if;
   end Begin_Candidacy;

   procedure Decide_Vote
     (Request_Term : Term_Type;
      Candidate    : ServerID_Type;
      Up_To_Date   : Boolean;
      Current_Term : Term_Type;
      Voted_For    : in out ServerID_Type;
      Granted      : out Boolean) is
   begin
      Granted :=
        Request_Term = Current_Term
        and then Up_To_Date
        and then Candidate /= NULL_SERVER
        and then (Voted_For = NULL_SERVER or else Voted_For = Candidate);
      if Granted then
         Voted_For := Candidate;
      end if;
   end Decide_Vote;

   procedure Record_Vote
     (Votes         : in out Server_Flags;
      From          : ServerID_Type;
      Vote_Granted  : Boolean;
      Response_Term : Term_Type;
      Current_Term  : Term_Type) is
   begin
      if From in Votes'Range
        and then Vote_Granted
        and then Response_Term = Current_Term
      then
         Votes (From) := True;
      end if;
   end Record_Vote;

   function Follower_Commit
     (Commit        : TransactionLogIndex_Type;
      Leader_Commit : TransactionLogIndex_Type;
      Known_Upper   : TransactionLogIndex_Type)
      return TransactionLogIndex_Type
   is (TransactionLogIndex_Type'Max
         (Commit,
          TransactionLogIndex_Type'Min (Leader_Commit, Known_Upper)));

   procedure Note_Accepted
     (Reported  : TransactionLogIndex_Type;
      Log_Upper : TransactionLogIndex_Type;
      Match     : in out TransactionLogIndex_Type;
      Next      : in out TransactionLogIndex_Type) is
   begin
      if Reported <= Log_Upper then
         Match := TransactionLogIndex_Type'Max (Match, Reported);
         Next  := Match;
      end if;
   end Note_Accepted;

end Raft.Rules;
