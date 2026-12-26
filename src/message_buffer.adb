package body Message_Buffer with SPARK_Mode => On is

   function Next (S : Slot_Type) return Slot_Type is
     (if S = Slot_Type'Last then 0 else S + 1);

   procedure Clear (B : in out Buffer) is
   begin
      B.Head := 0;
      B.Tail := 0;
   end Clear;

   procedure Append
     (B : in out Buffer; Data : Stream_Element_Array)
   is
      Old_Length : constant Slot_Type := Content_Length (B) with Ghost;
      Idx        : Slot_Type := B.Tail;
   begin
      for I in Data'Range loop
         B.Storage (Idx) := Data (I);
         Idx             := Next (Idx);

         pragma Loop_Invariant
           (Idx = Slot (B.Head, Old_Length + (I - Data'First) + 1));
         pragma Loop_Invariant
           (for all K in Slot_Type =>
              (if K < Old_Length
               then B.Storage (Slot (B.Head, K))
                    = B.Storage'Loop_Entry (Slot (B.Head, K))));
         pragma Loop_Invariant
           (for all J in Data'First .. I =>
              B.Storage (Slot (B.Head, Old_Length + (J - Data'First)))
              = Data (J));
      end loop;

      B.Tail := Idx;
   end Append;

   procedure Extract
     (B    : in out Buffer;
      Data : out Stream_Element_Array;
      Last : out Stream_Element_Offset)
   is
      Old_Length : constant Slot_Type := Content_Length (B) with Ghost;
      Old_Head   : constant Slot_Type := B.Head with Ghost;
   begin
      Last := Data'First - 1;

      for I in Data'Range loop
         exit when B.Head = B.Tail;

         Data (I) := B.Storage (B.Head);
         B.Head   := Next (B.Head);
         Last     := I;

         pragma Loop_Invariant (Last = I);
         pragma Loop_Invariant (I - Data'First < Old_Length);
         pragma Loop_Invariant
           (Content_Length (B) = Old_Length - (I - Data'First) - 1);
         pragma Loop_Invariant
           (B.Head = Slot (Old_Head, (I - Data'First) + 1));
         pragma Loop_Invariant
           (for all J in Data'First .. I =>
              Data (J)'Initialized
              and then
                Data (J) = B.Storage (Slot (Old_Head, J - Data'First)));
      end loop;
   end Extract;

   function To_Array (B : Buffer) return Stream_Element_Array is
      Result : Stream_Element_Array (1 .. Content_Length (B))
        with Relaxed_Initialization;
      Idx    : Slot_Type := B.Head;
   begin
      for I in Result'Range loop
         Result (I) := B.Storage (Idx);
         Idx        := Next (Idx);

         pragma Loop_Invariant (Idx = Slot (B.Head, I));
         pragma Loop_Invariant
           (for all J in 1 .. I =>
              Result (J)'Initialized
              and then Result (J) = B.Storage (Slot (B.Head, J - 1)));
      end loop;

      return Result;
   end To_Array;

   procedure From_Array (Data : Stream_Element_Array; B : in out Buffer) is
   begin
      Clear (B);
      Append (B, Data);
   end From_Array;

end Message_Buffer;
