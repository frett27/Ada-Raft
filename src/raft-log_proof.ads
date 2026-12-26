with Raft.Bounded_Log;

--  Proof-only instance: GNATprove analyses generics through their instances,
--  and the runtime one (Raft.Log_Storage) holds pointers.
package Raft.Log_Proof with SPARK_Mode => On is

   package Term_Log is new Raft.Bounded_Log
     (Element_Type => Term_Type, Default => 0, Capacity => 100);

end Raft.Log_Proof;
