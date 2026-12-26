with Raft.Bounded_Log;
with Raft.Log_Core;

--  Proof-only instances: GNATprove analyses generics through their instances,
--  and the runtime ones (Raft.Log_Storage) hold pointers.
package Raft.Log_Proof with SPARK_Mode => On is

   --  Stands for a command: Value is what must never be altered.
   type Element is record
      Value : Integer   := 0;
      Term  : Term_Type := 0;
   end record;

   type Batch is array (TransactionLogIndex_Type range <>) of Element;

   function Term_Of (E : Element) return Term_Type is (E.Term);

   package Logs is new Raft.Bounded_Log
     (Element_Type => Element, Default => (0, 0), Capacity => 100);

   package Core is new Raft.Log_Core
     (Element_Type => Element,
      Batch        => Batch,
      Term_Of      => Term_Of,
      Logs         => Logs);

end Raft.Log_Proof;
