with Ada.Streams; use Ada.Streams;

--  Snapshot bytes: header, cutting into chunks, and reassembly (§7).
package Raft.Snapshot_Transfer with SPARK_Mode => On is

   ------------------------------------------------------------------
   --  Header: index and term of the last entry covered
   ------------------------------------------------------------------

   HEADER_BYTES : constant := 8;

   --  Byte Rank (0 = lowest) of Value.
   function Byte (Value : Natural; Rank : Natural) return Stream_Element is
     (case Rank is
         when 0      => Stream_Element (Value mod 256),
         when 1      => Stream_Element ((Value / 2**8) mod 256),
         when 2      => Stream_Element ((Value / 2**16) mod 256),
         when others => Stream_Element ((Value / 2**24) mod 256))
     with Global => null,
          Pre    => Rank <= 3;

   function Has_Header
     (Data   : Snapshot_Blob;
      Length : Snapshot_Length;
      Index  : TransactionLogIndex_Type;
      Term   : Term_Type) return Boolean
   is (Length >= HEADER_BYTES
       and then
         (for all I in 1 .. HEADER_BYTES =>
            Data (I) =
              (if I <= 4
               then Byte (Natural (Index), I - 1)
               else Byte (Natural (Term), I - 5))))
     with Global => null;

   procedure Write_Header
     (Data  : in out Snapshot_Blob;
      Index : TransactionLogIndex_Type;
      Term  : Term_Type)
     with Global => null,
          Post   => Has_Header (Data, HEADER_BYTES, Index, Term);

   ------------------------------------------------------------------
   --  Leader: next chunk to send
   ------------------------------------------------------------------

   procedure Next_Chunk
     (Data         : Snapshot_Blob;
      Length       : Snapshot_Length;
      Offset       : Natural;
      Chunk        : out Snapshot_Chunk;
      Chunk_Length : out Natural;
      Done         : out Boolean)
     with Global => null,
          Pre    => Offset < Length,
          Post   =>
            Chunk_Length in 1 .. MAX_SNAPSHOT_CHUNK
            and then Offset + Chunk_Length <= Length
            and then Done = (Offset + Chunk_Length = Length)
            and then
              (for all I in 1 .. Chunk_Length =>
                 Chunk (I) = Data (Offset + I));

   ------------------------------------------------------------------
   --  Follower: reassembly
   ------------------------------------------------------------------

   --  Data (1 .. Length) was received without a hole, all from the snapshot
   --  that ends at Index and Term.
   type Reception is record
      Active : Boolean                  := False;
      Index  : TransactionLogIndex_Type := TransactionLogIndex_Type'First;
      Term   : Term_Type                := 0;
      Length : Snapshot_Length          := 0;
      Data   : Snapshot_Blob            := (others => 0);
   end record;

   --  Stored is False for a chunk that does not directly follow the bytes
   --  already received, or belongs to another snapshot. Nothing changes then.
   procedure Receive_Chunk
     (R            : in out Reception;
      Index        : TransactionLogIndex_Type;
      Term         : Term_Type;
      Offset       : Natural;
      Chunk        : Snapshot_Chunk;
      Chunk_Length : Natural;
      Stored       : out Boolean)
     with Global => null,
          Post   =>
            (if Stored
             then R.Active
                  and then R.Index = Index
                  and then R.Term = Term
                  and then Chunk_Length <= MAX_SNAPSHOT_CHUNK
                  and then Offset <= MAX_SNAPSHOT_BYTES - Chunk_Length
                  and then R.Length = Offset + Chunk_Length
                  and then
                    (if Offset > 0
                     then R'Old.Active
                          and then R'Old.Index = Index
                          and then R'Old.Term = Term
                          and then R'Old.Length = Offset)
                  and then
                    (for all I in 1 .. Offset => R.Data (I) = R'Old.Data (I))
                  and then
                    (for all I in 1 .. Chunk_Length =>
                       R.Data (Offset + I) = Chunk (I))
             else R = R'Old);

end Raft.Snapshot_Transfer;
