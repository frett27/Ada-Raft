package body Raft.Log_Core with SPARK_Mode => On is

   --  Free slots kept for new entries when retaining compacted ones.
   HEADROOM : constant := LEADER_RESERVE + 10;

   procedure Append_Entries
     (L             : in out Log_Type;
      S             : Snapshot_Mark;
      Commit        : in out Index;
      Prev_Upper    : Index;
      Prev_Term     : Term_Type;
      Entries       : Batch;
      Count         : Natural;
      Leader_Commit : Index;
      Result        : out Append_Result)
   is
      Old_L  : constant Log_Type := L with Ghost;
      At_Pos : Index;
      Stored : Natural := 0;
   begin
      Result := (Accepted => False, Position => Commit, Conflict_Term => 0);

      if Prev_Upper > L.Upper then
         Result.Position := L.Upper;
         return;
      end if;

      --  Already compacted here, hence committed: resume from there.
      if Prev_Upper < L.Base
        or else not Knows_Term_Before (L, S, Prev_Upper)
        or else Prev_Upper > MAX_UPPER
      then
         return;
      end if;

      if Term_Before (L, S, Prev_Upper) /= Prev_Term then
         Result.Conflict_Term := Term_Before (L, S, Prev_Upper);

         --  Skip the whole run of entries of that term.
         if Prev_Upper > Commit then
            Result.Position := Prev_Upper - 1;
            while Result.Position > Commit
              and then Term_Before (L, S, Result.Position)
                       = Result.Conflict_Term
            loop
               pragma Loop_Invariant
                 (Result.Position in Commit + 1 .. L.Upper);
               pragma Loop_Invariant (not Result.Accepted);
               pragma Loop_Variant (Decreases => Result.Position);
               Result.Position := Result.Position - 1;
            end loop;
         end if;
         return;
      end if;

      --  No legitimate leader disagrees with a committed entry.
      for K in 1 .. Count loop
         At_Pos := Prev_Upper + Index (K) - 1;
         exit when At_Pos >= Commit;
         if Term_Of (Get (L, At_Pos)) /= Term_Of (Entries (Index (K))) then
            return;
         end if;
         pragma Loop_Invariant
           (for all J in 1 .. Index (K) =>
              Prev_Upper + J - 1 < Commit
              and then Term_Of (Get (L, Prev_Upper + J - 1))
                       = Term_Of (Entries (J)));
      end loop;

      for K in 1 .. Count loop
         At_Pos := Prev_Upper + Index (K) - 1;
         exit when not Fits (L, At_Pos);

         if not Contains (L, At_Pos) then
            Put (L, At_Pos, Entries (Index (K)));
         elsif Term_Of (Get (L, At_Pos)) /= Term_Of (Entries (Index (K)))
         then
            --  Conflict: this entry and all that follow are obsolete.
            Truncate (L, At_Pos);
            Put (L, At_Pos, Entries (Index (K)));
         end if;
         Stored := K;

         pragma Loop_Invariant (Stored = K);
         pragma Loop_Invariant (Valid (L, S, Commit));
         pragma Loop_Invariant (L.Base = Old_L.Base);
         pragma Loop_Invariant (L.Upper >= Prev_Upper + Index (K));
         pragma Loop_Invariant
           (for all I in Index =>
              (if I >= L.Base and then I < Commit
               then Get (L, I) = Get (Old_L, I)));
         pragma Loop_Invariant
           (for all J in 1 .. Index (K) =>
              Term_Of (Get (L, Prev_Upper + J - 1))
              = Term_Of (Entries (J)));
      end loop;

      Result :=
        (Accepted      => True,
         Position      =>
           (if Stored = 0 then Prev_Upper else Prev_Upper + Index (Stored)),
         Conflict_Term => 0);
      Commit := Follower_Commit (Commit, Leader_Commit, Result.Position);
   end Append_Entries;

   function Plan_Send
     (L         : Log_Type;
      S         : Snapshot_Mark;
      Next      : Index;
      Max_Count : Positive) return Send_Plan
   is
      From : constant Index := Index'Min (Next, L.Upper);
   begin
      if From < L.Base or else not Knows_Term_Before (L, S, From) then
         return
           (Use_Snapshot => True,
            Prev_Upper   => From,
            Prev_Term    => 0,
            Count        => 0);
      end if;

      return
        (Use_Snapshot => False,
         Prev_Upper   => From,
         Prev_Term    => Term_Before (L, S, From),
         Count        =>
           Natural'Min (Natural (L.Upper) - Natural (From), Max_Count));
   end Plan_Send;

   procedure Back_Up
     (L             : Log_Type;
      S             : Snapshot_Mark;
      Retry         : Index;
      Conflict_Term : Term_Type;
      Match         : in out Index;
      Next          : in out Index)
   is
      Low      : constant Index := Index'Min (Retry, L.Upper);
      Position : Index := Index'Min (Next, L.Upper);
   begin
      Match := Index'Min (Match, Retry);

      --  Our own last entry of the conflicting term, if we have one before
      --  the refused position, may match: try there first.
      if Conflict_Term /= 0 and then Position > 1 then
         if Position = Next then
            Position := Position - 1;
         end if;

         while Position > Low loop
            pragma Loop_Invariant (Position <= L.Upper);
            pragma Loop_Invariant (Position < Next);
            pragma Loop_Variant (Decreases => Position);

            if Knows_Term_Before (L, S, Position)
              and then Term_Before (L, S, Position) = Conflict_Term
            then
               Next := Position;
               return;
            end if;
            Position := Position - 1;
         end loop;
      end if;

      Next := Low;
   end Back_Up;

   function Holders
     (Match : Index_Array; Position : Index) return Server_Flags is
   begin
      return Result : Server_Flags (1 .. Match'Last) := (others => False) do
         for S in Match'Range loop
            Result (S) := Match (S) >= Position;
            pragma Loop_Invariant
              (for all T in 1 .. S => Result (T) = (Match (T) >= Position));
         end loop;
      end return;
   end Holders;

   function New_Leader_Commit
     (L            : Log_Type;
      S            : Snapshot_Mark;
      Commit       : Index;
      Match        : Index_Array;
      Self         : ServerID_Type;
      Current_Term : Term_Type) return Index
   is
      Position : Index := L.Upper;
   begin
      while Position > Commit loop
         pragma Loop_Invariant (Position <= L.Upper);
         pragma Loop_Variant (Decreases => Position);

         if Term_Before (L, S, Position) = Current_Term
           and then Has_Majority (Holders (Match, Position), Self)
         then
            return Position;
         end if;
         Position := Position - 1;
      end loop;

      return Commit;
   end New_Leader_Commit;

   --  Remove compacted entries, except the last Retention ones as long as
   --  enough slots stay free.
   procedure Trim
     (L : in out Log_Type; S : Snapshot_Mark; Retention : Natural)
     with Global => null,
          Pre  => Valid (L, S),
          Post =>
            Valid (L, S)
            and then L.Upper = L.Upper'Old
            and then L.Base >= L.Base'Old
            and then
              (for all I in Index =>
                 (if I >= Upper (S) and then I < L.Upper
                  then Contains (L, I)
                       and then Get (L, I) = Get (L'Old, I)));

   procedure Trim
     (L : in out Log_Type; S : Snapshot_Mark; Retention : Natural)
   is
      Uncovered : constant Natural :=
        Natural (L.Upper) - Natural (Upper (S));
      Room      : constant Natural :=
        Natural'Max (0, Integer (Capacity) - HEADROOM - Uncovered);
      Covered   : constant Natural :=
        Natural (Upper (S)) - Natural (L.Base);
      Keep      : constant Natural :=
        Natural'Min (Covered, Natural'Min (Retention, Room));
   begin
      if Covered > Keep then
         Compact_Prefix (L, Upper (S) - Index'Base (Keep) - 1);
      end if;
   end Trim;

   procedure Compact
     (L         : in out Log_Type;
      S         : in out Snapshot_Mark;
      Applied   : Index;
      Retention : Natural) is
   begin
      S :=
        (Exists => True,
         Index  => Applied - 1,
         Term   => Term_Before (L, S, Applied));
      Trim (L, S, Retention);
   end Compact;

   procedure Install_Snapshot
     (L         : in out Log_Type;
      S         : in out Snapshot_Mark;
      Commit    : in out Index;
      Last      : Index;
      Last_Term : Term_Type;
      Retention : Natural;
      Installed : out Boolean) is
   begin
      Installed := Last <= MAX_UPPER and then Last >= Commit;
      if not Installed then
         return;
      end if;

      if Contains (L, Last) and then Term_Of (Get (L, Last)) = Last_Term then
         --  Our log goes further and agrees: keep what follows.
         S := (True, Last, Last_Term);
         Trim (L, S, Retention);
      else
         Reset_After_Snapshot (L, Last);
         S := (True, Last, Last_Term);
      end if;
      Commit := Upper (S);
   end Install_Snapshot;

end Raft.Log_Core;
