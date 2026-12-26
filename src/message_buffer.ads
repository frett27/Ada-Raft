with Ada.Streams; use Ada.Streams;

--  Fixed-capacity FIFO of stream elements (circular buffer).
--  One slot is always left free so that Head = Tail means "empty".
package Message_Buffer with SPARK_Mode => On is

   MAX_SIZE : constant Stream_Element_Offset := 1_000_000;

   subtype Slot_Type is Stream_Element_Offset range 0 .. MAX_SIZE - 1;

   type Buffer is record
      Storage : Stream_Element_Array (Slot_Type);
      Head    : Slot_Type := 0;
      Tail    : Slot_Type := 0;
   end record;

   function Is_Empty (B : Buffer) return Boolean is (B.Head = B.Tail)
     with Global => null;

   function Content_Length (B : Buffer) return Slot_Type is
     (if B.Tail >= B.Head
      then B.Tail - B.Head
      else MAX_SIZE - B.Head + B.Tail)
     with Global => null;

   --  Physical slot reached after Offset steps from From.
   function Slot (From, Offset : Slot_Type) return Slot_Type is
     (if Offset < MAX_SIZE - From
      then From + Offset
      else Offset - (MAX_SIZE - From))
     with Global => null;

   --  Element at logical position Offset (0 = next one to be extracted).
   function Element
     (B : Buffer; Offset : Slot_Type) return Stream_Element
   is (B.Storage (Slot (B.Head, Offset)))
     with Ghost,
          Global => null,
          Pre    => Offset < Content_Length (B);

   --  Array bounds for which index arithmetic cannot overflow.
   function Has_Safe_Bounds (Data : Stream_Element_Array) return Boolean is
     (Data'First >= 0 and then Data'Last < Stream_Element_Offset'Last)
     with Global => null;

   function Size (Data : Stream_Element_Array) return Stream_Element_Offset is
     (if Data'Last < Data'First then 0 else Data'Last - Data'First + 1)
     with Global => null,
          Pre    => Has_Safe_Bounds (Data);

   --  Resets the indices only. Storage keeps stale bytes, which can never be
   --  read back: zeroing 1 MB per decoded message dominated the RPC path.
   procedure Clear (B : in out Buffer)
     with Global => null,
          Post => Is_Empty (B) and then Content_Length (B) = 0;

   procedure Append
     (B : in out Buffer; Data : Stream_Element_Array)
     with Global => null,
          Pre =>
            Has_Safe_Bounds (Data)
            and then Size (Data) < MAX_SIZE - Content_Length (B),
          Post =>
            Content_Length (B) = Content_Length (B'Old) + Size (Data)
            --  what was already queued is unchanged
            and then
              (for all K in Slot_Type =>
                 (if K < Content_Length (B'Old)
                  then Element (B, K) = Element (B'Old, K)))
            --  Data follows, in order
            and then
              (for all J in Data'Range =>
                 Element (B, Content_Length (B'Old) + (J - Data'First))
                 = Data (J));

   --  Moves up to Data'Length elements out of B. Last is Data'First - 1 when
   --  nothing was available.
   procedure Extract
     (B    : in out Buffer;
      Data : out Stream_Element_Array;
      Last : out Stream_Element_Offset)
     with Global => null,
          Relaxed_Initialization => Data,
          --  Bounds spelled out: Data has no value yet, only bounds.
          Pre  =>
            Data'First >= 0 and then Data'Last < Stream_Element_Offset'Last,
          Post =>
            Last - Data'First + 1 =
              Stream_Element_Offset'Min
                ((if Data'Last < Data'First
                  then 0
                  else Data'Last - Data'First + 1),
                 Content_Length (B'Old))
            and then
              Content_Length (B)
              = Content_Length (B'Old) - (Last - Data'First + 1)
            --  oldest elements come out first, in order
            and then
              (for all J in Data'First .. Last =>
                 Data (J)'Initialized
                 and then Data (J) = Element (B'Old, J - Data'First))
            --  the rest stays queued, in order
            and then
              (for all K in Slot_Type =>
                 (if K < Content_Length (B)
                  then Element (B, K)
                       = Element (B'Old, K + (Last - Data'First + 1))));

   function To_Array (B : Buffer) return Stream_Element_Array
     with Global => null,
          Post =>
            To_Array'Result'First = 1
            and then To_Array'Result'Last = Content_Length (B)
            and then
              (for all J in To_Array'Result'Range =>
                 To_Array'Result (J) = Element (B, J - 1));

   procedure From_Array (Data : Stream_Element_Array; B : in out Buffer)
     with Global => null,
          Pre  => Has_Safe_Bounds (Data) and then Size (Data) < MAX_SIZE,
          Post =>
            Content_Length (B) = Size (Data)
            and then
              (for all J in Data'Range =>
                 Element (B, J - Data'First) = Data (J));

end Message_Buffer;
