with AUnit;            use AUnit;
with AUnit.Test_Cases; use AUnit.Test_Cases;

--  One test per way of breaking Raft's safety rules (paper, figures 2 and 13).
package Test_Raft_Safety is

   type Raft_Safety_Tests is new Test_Cases.Test_Case with null record;

   procedure Register_Tests (T : in out Raft_Safety_Tests);

   function Name (T : Raft_Safety_Tests) return Message_String;

   procedure Test_Conflicting_Suffix_Is_Removed
     (T : in out Test_Cases.Test_Case'Class);
   procedure Test_Empty_Log_Candidate_Loses
     (T : in out Test_Cases.Test_Case'Class);
   procedure Test_Old_Vote_Is_Not_Counted
     (T : in out Test_Cases.Test_Case'Class);
   procedure Test_One_Vote_After_Step_Down
     (T : in out Test_Cases.Test_Case'Class);
   procedure Test_First_Entry_Needs_Majority
     (T : in out Test_Cases.Test_Case'Class);
   procedure Test_Old_Append_Response_Is_Ignored
     (T : in out Test_Cases.Test_Case'Class);
   procedure Test_Old_Snapshot_Does_Not_Rewind
     (T : in out Test_Cases.Test_Case'Class);
   procedure Test_Incomplete_Snapshot_Is_Refused
     (T : in out Test_Cases.Test_Case'Class);
   procedure Test_Full_Pending_Table_Is_Busy
     (T : in out Test_Cases.Test_Case'Class);

   procedure Test_Mixed_Snapshots_Are_Refused
     (T : in out Test_Cases.Test_Case'Class);

   procedure Test_Replaced_Command_Is_Not_Confirmed
     (T : in out Test_Cases.Test_Case'Class);

   procedure Test_New_Leader_Commits_Old_Entries
     (T : in out Test_Cases.Test_Case'Class);

end Test_Raft_Safety;
