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

   function May_Grant_Vote
     (Request_Term : Term_Type;
      Current_Term : Term_Type;
      Voted_For    : ServerID_Type;
      Candidate    : ServerID_Type;
      Up_To_Date   : Boolean) return Boolean
   is (Request_Term >= Current_Term
       and then (Voted_For = NULL_SERVER or else Voted_For = Candidate)
       and then Up_To_Date);

   function Leader_Commit
     (Commit    : TransactionLogIndex_Type;
      Log_Upper : TransactionLogIndex_Type;
      Holds     : Server_Flags;
      Self      : ServerID_Type) return TransactionLogIndex_Type
   is (if Log_Upper > Commit and then Has_Majority (Holds, Self)
       then Commit + 1
       else Commit);

   function Follower_Commit
     (Commit        : TransactionLogIndex_Type;
      Leader_Commit : TransactionLogIndex_Type;
      Known_Upper   : TransactionLogIndex_Type)
      return TransactionLogIndex_Type
   is (TransactionLogIndex_Type'Max
         (Commit,
          TransactionLogIndex_Type'Min (Leader_Commit, Known_Upper)));

end Raft.Rules;
