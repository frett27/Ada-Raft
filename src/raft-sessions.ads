--  Client sessions kept by the leader, to apply a retried command only once
--  (book §6.3). Sessions are local to a node: they are not replicated.
package Raft.Sessions with SPARK_Mode => On is

   MAX_PENDING   : constant := 16;
   MAX_SESSIONS  : constant := 16;
   MAX_COMPLETED : constant := 8;

   --  A command in the log that is not known to be committed yet. Term tells
   --  it from another entry stored later at the same index.
   type Pending_Entry is record
      Active    : Boolean                  := False;
      Log_Index : TransactionLogIndex_Type := TransactionLogIndex_Type'First;
      Term      : Term_Type                := 0;
      Client_Id : Client_Id_Type           := NO_CLIENT_ID;
      Serial    : Client_Serial_Type       := 0;
   end record;

   subtype Pending_Index is Positive range 1 .. MAX_PENDING;
   type Pending_Table is array (Pending_Index) of Pending_Entry;

   type Completed_Entry is record
      Valid     : Boolean                  := False;
      Serial    : Client_Serial_Type       := 0;
      Log_Index : TransactionLogIndex_Type := TransactionLogIndex_Type'First;
   end record;

   subtype Completed_Index is Positive range 1 .. MAX_COMPLETED;
   type Completed_Table is array (Completed_Index) of Completed_Entry;

   type Session is record
      Active              : Boolean         := False;
      Client_Id           : Client_Id_Type  := NO_CLIENT_ID;
      Last_Activity_Epoch : Natural         := 0;
      Completed           : Completed_Table := (others => <>);
   end record;

   subtype Session_Index is Positive range 1 .. MAX_SESSIONS;
   type Session_Table is array (Session_Index) of Session;

   ------------------------------------------------------------------
   --  Queries
   ------------------------------------------------------------------

   function Is_Session
     (T : Session_Table; I : Session_Index; Id : Client_Id_Type)
      return Boolean
   is (T (I).Active and then T (I).Client_Id = Id)
     with Global => null;

   function Has_Session
     (T : Session_Table; Id : Client_Id_Type) return Boolean
   is (for some I in Session_Index => Is_Session (T, I, Id))
     with Global => null;

   --  No client has two sessions.
   function Is_Unique (T : Session_Table) return Boolean is
     (for all I in Session_Index =>
        (for all J in Session_Index =>
           (if T (I).Active and then T (J).Active
              and then T (I).Client_Id = T (J).Client_Id
            then I = J)))
     with Ghost,
          Global => null;

   function Is_Completed
     (S : Session; Serial : Client_Serial_Type) return Boolean
   is (for some I in Completed_Index =>
         S.Completed (I).Valid and then S.Completed (I).Serial = Serial)
     with Global => null;

   function Is_Pending
     (P : Pending_Table; Id : Client_Id_Type; Serial : Client_Serial_Type)
      return Boolean
   is (for some I in Pending_Index =>
         P (I).Active
         and then P (I).Client_Id = Id
         and then P (I).Serial = Serial)
     with Global => null;

   function Has_Room (P : Pending_Table) return Boolean is
     (for some I in Pending_Index => not P (I).Active)
     with Global => null;

   --  0 when the client has no session.
   function Find (T : Session_Table; Id : Client_Id_Type) return Natural
     with Global => null,
          Post   =>
            (if Find'Result = 0
             then not Has_Session (T, Id)
             else Find'Result in Session_Index
                  and then Is_Session (T, Find'Result, Id));

   ------------------------------------------------------------------
   --  Session life
   ------------------------------------------------------------------

   --  Created is False when the table is full.
   procedure Create
     (T       : in out Session_Table;
      Id      : Client_Id_Type;
      Epoch   : Natural;
      Created : out Boolean)
     with Global => null,
          Pre    => Is_Unique (T),
          Post   =>
            Is_Unique (T)
            and then (if Created then Has_Session (T, Id) else T = T'Old)
            and then
              (for all I in Session_Index =>
                 (if T'Old (I).Active then T (I) = T'Old (I)));

   procedure Touch
     (T : in out Session_Table; Id : Client_Id_Type; Epoch : Natural)
     with Global => null,
          Post   =>
            (for all I in Session_Index =>
               T (I).Active = T'Old (I).Active
               and then T (I).Client_Id = T'Old (I).Client_Id
               and then T (I).Completed = T'Old (I).Completed
               and then
                 (if Is_Session (T, I, Id) and then Is_Unique (T)
                  then T (I).Last_Activity_Epoch = Epoch));

   --  Close every session idle for more than Max_Idle epochs, and forget its
   --  pending commands.
   procedure Expire
     (T        : in out Session_Table;
      P        : in out Pending_Table;
      Epoch    : Natural;
      Max_Idle : Positive)
     with Global => null,
          Pre    => Is_Unique (T),
          Post   =>
            Is_Unique (T)
            and then
              (for all I in Session_Index =>
                 (if T'Old (I).Active
                    and then Epoch > T'Old (I).Last_Activity_Epoch
                    and then
                      Epoch - T'Old (I).Last_Activity_Epoch > Max_Idle
                  then not T (I).Active
                  else T (I) = T'Old (I)));

   ------------------------------------------------------------------
   --  Commands
   ------------------------------------------------------------------

   type Verdict is
     (Unknown_Client, Already_Done, In_Progress, No_Room, New_Command);

   --  Log_Index: where the command is, for Already_Done.
   procedure Classify
     (T         : Session_Table;
      P         : Pending_Table;
      Id        : Client_Id_Type;
      Serial    : Client_Serial_Type;
      Result    : out Verdict;
      Log_Index : out TransactionLogIndex_Type)
     with Global => null,
          Pre    => Is_Unique (T),
          Post   =>
            --  a command is new only if it is neither waiting nor remembered
            (if Result = New_Command
             then Has_Session (T, Id)
                  and then not Is_Pending (P, Id, Serial)
                  and then
                    (for all I in Session_Index =>
                       (if Is_Session (T, I, Id)
                        then not Is_Completed (T (I), Serial)))
                  and then Has_Room (P))
            and then (Result = Unknown_Client) = (not Has_Session (T, Id));

   procedure Track
     (P         : in out Pending_Table;
      Id        : Client_Id_Type;
      Serial    : Client_Serial_Type;
      Log_Index : TransactionLogIndex_Type;
      Term      : Term_Type)
     with Global => null,
          Pre    => Has_Room (P),
          Post   =>
            Is_Pending (P, Id, Serial)
            and then
              (for all I in Pending_Index =>
                 (if P'Old (I).Active then P (I) = P'Old (I)));

   procedure Remember
     (S         : in out Session;
      Serial    : Client_Serial_Type;
      Log_Index : TransactionLogIndex_Type)
     with Global => null,
          Post   =>
            Is_Completed (S, Serial)
            and then S.Active = S.Active'Old
            and then S.Client_Id = S.Client_Id'Old;

   --  The entry at P (I).Log_Index is now committed, with term Entry_Term.
   --  Success only if it is really the command of this client.
   procedure Resolve
     (T          : in out Session_Table;
      P          : in out Pending_Table;
      I          : Pending_Index;
      Entry_Term : Term_Type;
      Success    : out Boolean)
     with Global => null,
          Pre    => Is_Unique (T) and then P (I).Active,
          Post   =>
            Is_Unique (T)
            and then not P (I).Active
            and then Success = (Entry_Term = P'Old (I).Term)
            and then
              (if Success
               then
                 (for all K in Session_Index =>
                    (if Is_Session (T, K, P'Old (I).Client_Id)
                     then Is_Completed (T (K), P'Old (I).Serial)))
               else T = T'Old)
            and then
              (for all K in Pending_Index =>
                 (if K /= I then P (K) = P'Old (K)));

end Raft.Sessions;
