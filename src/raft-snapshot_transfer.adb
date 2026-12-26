package body Raft.Snapshot_Transfer with SPARK_Mode => On is

   procedure Write_Header
     (Data  : in out Snapshot_Blob;
      Index : TransactionLogIndex_Type;
      Term  : Term_Type) is
   begin
      for I in 1 .. HEADER_BYTES loop
         Data (I) :=
           (if I <= 4
            then Byte (Natural (Index), I - 1)
            else Byte (Natural (Term), I - 5));
         pragma Loop_Invariant
           (for all J in 1 .. I =>
              Data (J) =
                (if J <= 4
                 then Byte (Natural (Index), J - 1)
                 else Byte (Natural (Term), J - 5)));
      end loop;
   end Write_Header;

   procedure Next_Chunk
     (Data         : Snapshot_Blob;
      Length       : Snapshot_Length;
      Offset       : Natural;
      Chunk        : out Snapshot_Chunk;
      Chunk_Length : out Natural;
      Done         : out Boolean) is
   begin
      Chunk        := (others => 0);
      Chunk_Length := Natural'Min (Length - Offset, MAX_SNAPSHOT_CHUNK);
      Done         := Offset + Chunk_Length = Length;

      for I in 1 .. Chunk_Length loop
         Chunk (I) := Data (Offset + I);
         pragma Loop_Invariant
           (for all J in 1 .. I => Chunk (J) = Data (Offset + J));
      end loop;
   end Next_Chunk;

   procedure Receive_Chunk
     (R            : in out Reception;
      Index        : TransactionLogIndex_Type;
      Term         : Term_Type;
      Offset       : Natural;
      Chunk        : Snapshot_Chunk;
      Chunk_Length : Natural;
      Stored       : out Boolean) is
   begin
      Stored :=
        Chunk_Length <= MAX_SNAPSHOT_CHUNK
        and then Offset <= MAX_SNAPSHOT_BYTES - Chunk_Length
        and then
          (Offset = 0
           or else (R.Active
                    and then R.Index = Index
                    and then R.Term = Term
                    and then R.Length = Offset));
      if not Stored then
         return;
      end if;

      R.Active := True;
      R.Index  := Index;
      R.Term   := Term;
      for I in 1 .. Chunk_Length loop
         R.Data (Offset + I) := Chunk (I);
         pragma Loop_Invariant
           (for all J in 1 .. I => R.Data (Offset + J) = Chunk (J));
         pragma Loop_Invariant
           (for all J in 1 .. Offset => R.Data (J) = R.Data'Loop_Entry (J));
      end loop;
      R.Length := Offset + Chunk_Length;
   end Receive_Chunk;

end Raft.Snapshot_Transfer;
