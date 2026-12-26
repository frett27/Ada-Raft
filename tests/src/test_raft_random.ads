with AUnit;            use AUnit;
with AUnit.Test_Cases; use AUnit.Test_Cases;

--  Random runs of a whole cluster over a bad network, with Raft's safety
--  properties checked after every step. Covers the code of Raft.Node that the
--  prover does not. Seeds are fixed: a failure can be replayed.
package Test_Raft_Random is

   type Raft_Random_Tests is new Test_Cases.Test_Case with null record;

   overriding procedure Register_Tests (T : in out Raft_Random_Tests);

   overriding function Name (T : Raft_Random_Tests) return Message_String;

   procedure Test_Three_Nodes (T : in out Test_Cases.Test_Case'Class);
   procedure Test_Four_Nodes (T : in out Test_Cases.Test_Case'Class);
   procedure Test_Five_Nodes (T : in out Test_Cases.Test_Case'Class);

end Test_Raft_Random;
