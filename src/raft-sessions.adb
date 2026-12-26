package body Raft.Sessions with SPARK_Mode => On is

   function Find (T : Session_Table; Id : Client_Id_Type) return Natural is
   begin
      for I in Session_Index loop
         if Is_Session (T, I, Id) then
            return I;
         end if;
         pragma Loop_Invariant
           (for all J in 1 .. I => not Is_Session (T, J, Id));
      end loop;
      return 0;
   end Find;

   procedure Create
     (T       : in out Session_Table;
      Id      : Client_Id_Type;
      Epoch   : Natural;
      Created : out Boolean) is
   begin
      Created := Find (T, Id) /= 0;
      if Created then
         return;
      end if;

      for I in Session_Index loop
         if not T (I).Active then
            T (I) :=
              (Active              => True,
               Client_Id           => Id,
               Last_Activity_Epoch => Epoch,
               Completed           => (others => <>));
            Created := True;
            pragma Assert (Is_Session (T, I, Id));
            return;
         end if;
      end loop;
   end Create;

   procedure Touch
     (T : in out Session_Table; Id : Client_Id_Type; Epoch : Natural)
   is
      I : constant Natural := Find (T, Id);
   begin
      if I /= 0 then
         T (I).Last_Activity_Epoch := Epoch;
      end if;
   end Touch;

   procedure Expire
     (T        : in out Session_Table;
      P        : in out Pending_Table;
      Epoch    : Natural;
      Max_Idle : Positive)
   is
      Old_T : constant Session_Table := T with Ghost;
   begin
      for I in Session_Index loop
         if T (I).Active
           and then Epoch > T (I).Last_Activity_Epoch
           and then Epoch - T (I).Last_Activity_Epoch > Max_Idle
         then
            for K in Pending_Index loop
               if P (K).Client_Id = T (I).Client_Id then
                  P (K).Active := False;
               end if;
            end loop;
            T (I) := (others => <>);
         end if;

         pragma Loop_Invariant
           (for all J in Session_Index =>
              (if J <= I
                 and then Old_T (J).Active
                 and then Epoch > Old_T (J).Last_Activity_Epoch
                 and then Epoch - Old_T (J).Last_Activity_Epoch > Max_Idle
               then not T (J).Active
               else T (J) = Old_T (J)));
      end loop;
   end Expire;

   procedure Classify
     (T         : Session_Table;
      P         : Pending_Table;
      Id        : Client_Id_Type;
      Serial    : Client_Serial_Type;
      Result    : out Verdict;
      Log_Index : out TransactionLogIndex_Type)
   is
      S : constant Natural := Find (T, Id);
   begin
      Log_Index := TransactionLogIndex_Type'First;

      if S = 0 then
         Result := Unknown_Client;
         return;
      end if;

      for I in Completed_Index loop
         if T (S).Completed (I).Valid
           and then T (S).Completed (I).Serial = Serial
         then
            Log_Index := T (S).Completed (I).Log_Index;
            Result    := Already_Done;
            return;
         end if;
         pragma Loop_Invariant
           (for all J in 1 .. I =>
              not (T (S).Completed (J).Valid
                   and then T (S).Completed (J).Serial = Serial));
      end loop;

      Result :=
        (if Is_Pending (P, Id, Serial) then In_Progress
         elsif not Has_Room (P) then No_Room
         else New_Command);
   end Classify;

   procedure Track
     (P         : in out Pending_Table;
      Id        : Client_Id_Type;
      Serial    : Client_Serial_Type;
      Log_Index : TransactionLogIndex_Type;
      Term      : Term_Type) is
   begin
      for I in Pending_Index loop
         if not P (I).Active then
            P (I) := (True, Log_Index, Term, Id, Serial);
            return;
         end if;
         pragma Loop_Invariant (for all J in 1 .. I => P (J).Active);
      end loop;
      pragma Assert (False);   --  excluded by Has_Room
   end Track;

   procedure Remember
     (S         : in out Session;
      Serial    : Client_Serial_Type;
      Log_Index : TransactionLogIndex_Type) is
   begin
      for I in Completed_Index loop
         if not S.Completed (I).Valid then
            S.Completed (I) := (True, Serial, Log_Index);
            return;
         end if;
      end loop;

      --  Full: drop the oldest.
      S.Completed (1 .. MAX_COMPLETED - 1) := S.Completed (2 .. MAX_COMPLETED);
      S.Completed (MAX_COMPLETED)          := (True, Serial, Log_Index);
   end Remember;

   procedure Resolve
     (T          : in out Session_Table;
      P          : in out Pending_Table;
      I          : Pending_Index;
      Entry_Term : Term_Type;
      Success    : out Boolean)
   is
      S : constant Natural := Find (T, P (I).Client_Id);
   begin
      Success := Entry_Term = P (I).Term;
      if Success and then S /= 0 then
         Remember (T (S), P (I).Serial, P (I).Log_Index);
      end if;
      P (I).Active := False;
   end Resolve;

end Raft.Sessions;
