# Raft test suite

This document describes the automated tests for the AdaRaft implementation and how they relate to the [Raft consensus paper](raft.pdf) (*In Search of an Understandable Consensus Algorithm*, Ongaro & Ousterhout).

The tests validate the implementation against the rules summarized in **Figure 2** (server behaviour and RPC semantics) and the safety properties in **Figure 3**.

## Running the tests

From the `tests/` crate:

```bash
cd tests
eval "$(alr printenv)"
gprbuild -P tests_raft.gpr
./bin/tests_raft
```

The suite uses [AUnit](https://github.com/AdaCore/aunit). A successful run reports all tests as `OK` with zero failed assertions.

> **Note:** `alr build` inside `tests/` may fail due to an Alire dependency resolution issue. Building with `gprbuild` after `alr printenv` is the supported workflow.

## Test architecture

Raft behaviour is tested through an **in-memory cluster** provided by the generic package `TestRaftSystem` (`tests/src/testraftsystem.ads`). Design choices follow [conception.md](conception.md):

| Mechanism | Role in tests |
|-----------|----------------|
| **External timers** | Election and heartbeat timeouts are counters decremented per epoch, not wall-clock delays. Timeouts can be forced with `TimeOut_SID_Election_Timer`. |
| **Message buffer** | Outgoing RPCs are queued; `Process_Pending_Messages` delivers them deterministically. |
| **Epochs** | `Advance_One_Epoch` / `Run_Steps` tick all timer counters by one, making multi-step scenarios reproducible. |
| **Direct injection** | `Inject_Message` calls `Handle_Message` on a node without going through the network — used for isolated RPC tests. |

Typical cluster size for focused tests: **3 nodes**. The integration stress test uses **11 nodes** over 200 epochs.

### Useful `TestRaftSystem` helpers

| API | Purpose |
|-----|---------|
| `Initialize_System` | Create a fresh cluster |
| `Elect_Leader (Starter, Max_Epochs)` | Trigger election and advance until a leader appears |
| `Run_Steps (Count)` | Deliver pending messages and advance epochs |
| `Send_Client_Command (Leader, Command)` | Append a client command on the leader |
| `Node_State`, `Node_Term`, `Node_Voted_For`, `Node_Log_*` | Inspect node state |
| `Set_Node_Term`, `Set_Node_Log_Entry`, … | Set up edge cases before injecting RPCs |
| `Dequeue_Request_Vote` | Read the next buffered `RequestVote` RPC without delivering it |
| `Node_Last_Log_Index` | Paper-correct index of the last stored log entry |
| `Validate_All_Nodes_Committed_TLogs_…` | Check committed log consistency across nodes |
| `Disconnect_Node`, `Connect_Node`, `Connect_All_Nodes` | Simulate network partitions (drops inter-node RPCs) |
| `Is_Node_Connected`, `Connected_Node_Count` | Inspect simulated connectivity |
| `Connected_Leader_Id` | Leader among connected nodes only (ignores stale partitioned leaders) |

## Mapping to the Raft paper

### Figure 2 — Rules for servers

| Paper rule | Section | Covered by |
|------------|---------|------------|
| Servers start as followers | §5.2 | `Test_Initial_All_Followers` |
| Election timeout → candidate | §5.2 | `Test_Election_Timeout_Becomes_Candidate` |
| Candidate increments term, votes for self | §5.2 | `Test_Election_Timeout_Becomes_Candidate` |
| Majority votes → leader | §5.2 | `Test_Leader_Elected_In_Cluster` |
| At most one leader per term | §5.2 / Fig. 3 | `Test_At_Most_One_Leader`, `Test_RaftSystem` |
| If RPC term **T > currentTerm**: set term, convert to follower | §5.1 | `Test_Step_Down_On_Higher_Term` |
| Candidate steps down on **AppendEntries** with term ≥ currentTerm | §5.2 | `Test_Step_Down_On_Equal_Term_AppendEntries` |
| Split vote eventually resolves to a leader | §5.2 | `Test_Split_Vote_Eventually_Elects_Leader` |
| Leader election under network partition | §5.2 | `Test_Network_Partition_Leader_Availability` |
| **RequestVote**: reply false if term < currentTerm | §5.2 | `Test_Reject_RequestVote_Stale_Term` |
| **RequestVote**: grant if eligible (term OK, vote available, log up-to-date) | §5.2, §5.4 | `Test_Grant_RequestVote_When_Eligible`, `Test_Up_To_Date_Candidate_Wins_Vote` |
| At most one vote per server per term | §5.2 | `Test_One_Vote_Per_Term` |
| **AppendEntries**: reply false if leader term < currentTerm | §5.3 | `Test_Reject_AppendEntries_Stale_Leader_Term` |
| **AppendEntries**: reply false if log mismatch at prevLogIndex/prevLogTerm | §5.3 | `Test_Reject_AppendEntries_Log_Mismatch` |
| Leader replicates entries to followers | §5.3 | `Test_AppendEntries_Replicates_Entry` |
| Leader advances `commitIndex` after majority replication | §5.3 rule 5 | `Test_Leader_Commit_After_Majority_Replication` |
| Leader sends heartbeats (empty AppendEntries) | §5.2 | Exercised indirectly during `Elect_Leader` / `Run_Steps` |
| **RequestVote** `lastLogIndex` encoding | §5.2, §5.4 | `Test_RequestVote_LastLogIndex_Uses_Upper_Bound` |

### Figure 3 — Safety properties

| Property | Section | Covered by |
|----------|---------|------------|
| **Election Safety** — at most one leader per term | §5.2 | State tests + `Test_RaftSystem`, random tests |
| **Leader Append-Only** | §5.3 | Partially via replication test |
| **Log Matching** | §5.3 | `Test_Reject_AppendEntries_Log_Mismatch` |
| **Leader Completeness** | §5.4 | `Test_Committed_Logs_Stay_Consistent`, `Test_Leader_Commit_After_Majority_Replication` |
| **State Machine Safety** | §5.4.3 | `Test_Committed_Logs_Stay_Consistent`, `Test_RaftSystem`, random tests |

## Test suites

### 1. Raft State Tests (`test_raft_states.adb`)

High-level state machine and election behaviour on a 3-node cluster.

| Test | What it checks | Paper reference |
|------|----------------|-----------------|
| **Initial all followers** | Every node starts as follower at term 0 | §5.2, Fig. 4 |
| **Election timeout to candidate** | Forced election timeout on node 1 → candidate, term incremented, self-vote | §5.2 |
| **Leader election** | After one node starts an election, a leader is elected within 40 epochs | §5.2 |
| **At most one leader** | Over 30 epochs with pending elections, never more than one leader | Fig. 3 (Election Safety) |
| **Network partition leader availability** | 5-node cluster, 300 epochs with random connect/disconnect on 2 nodes; leader disconnect every 25 epochs; client command every 10 epochs; after full reconnect + 100 sync epochs, **all 5 nodes** must match term/commit/log | §5.2, Fig. 3 |

### 2. Raft Protocol Tests (`test_raft_protocol.adb`)

Targeted RPC and log semantics. Most tests use `Inject_Message` for deterministic, isolated checks.

| Test | What it checks | Paper reference |
|------|----------------|-----------------|
| **Reject RequestVote stale term** | Follower at term 3 rejects `RequestVote` with term 2; `votedFor` unchanged | §5.2 RequestVote rule 1 |
| **Grant RequestVote when eligible** | Follower at term 1 grants vote to candidate 1 | §5.2 RequestVote rule 2 |
| **One vote per term** | Follower that already voted for candidate 1 does not vote for candidate 3 in the same term | §5.2 |
| **Step down on higher term** | Candidate receiving `AppendEntries` with a higher term becomes follower and adopts the new term | §5.1 |
| **Step down on equal term AppendEntries** | Candidate receiving `AppendEntries` with the same term as its own becomes follower | §5.2 |
| **Split vote eventually elects leader** | Five-node cluster with simultaneous elections; at most one leader per epoch; leader appears within 80 epochs | §5.2 |
| **Reject AppendEntries stale term** | Follower at term 3 ignores heartbeat with leader term 2; log unchanged | §5.3 AppendEntries rule 1 |
| **Reject AppendEntries log mismatch** | Follower with entry `(index=1, term=1)` rejects append when `prevLogTerm=2` | §5.3 AppendEntries rule 2 |
| **AppendEntries replicates entry** | After leader election, a client command is replicated to all nodes with matching term | §5.3 |
| **Up-to-date candidate wins vote** | Voter rejects outdated candidate, then grants vote to candidate with a longer/newer log | §5.4 |
| **Committed logs stay consistent** | Three client commands committed; all nodes pass the cluster-wide consistency check | Fig. 3 |
| **Leader commit after majority replication** | After one replicated command, leader `commitIndex` strictly increases | §5.3 rule 5 |
| **Even cluster election needs majority** | With 2 of 4 nodes connected no leader is elected; with 3 of 4 one is | §5.2 |
| **Even cluster commit needs majority** | An entry held by 2 of 4 nodes is not committed; with 3 of 4 commits resume | §5.3 rule 5 |
| **RequestVote lastLogIndex from last entry** | `Start_Election` sends the index and term of the last log entry, not the next free slot | §5.2, §5.4 |

### 3. Message Buffer Tests (`test_message_buffer.adb`)

Infrastructure used for serializing RPCs between nodes (not Raft logic per se, but required for reliable communication tests).

| Test | What it checks |
|------|----------------|
| Clear | Empty buffer after clear |
| From/To array roundtrip | Stream element serialization |
| Append and extract | FIFO message extraction |
| Extract from empty buffer | `End_Error` on empty buffer |
| Multiple appends | Ordering preserved across several appends |

### 4. Raft System Tests (`test_raft.adb`)

| Test | What it checks | Paper reference |
|------|----------------|-----------------|
| **Raft Leader Election** | 3-node integration: initial election, forced re-election on node 2 at epochs 13/17/21, client commands every 5 epochs; asserts a leader exists after each re-election | §5.2 |
| **Raft System Tests** | Long-running stress on 11 nodes over 200 epochs | Fig. 3 |

**Raft System Tests** (11-node stress) details:

- Random election timeouts every 7 epochs
- Client commands sent to the leader every 6 epochs (when a leader exists)
- Asserts at most one leader at every epoch
- Validates committed log consistency at the end

This test is verbose (debug logging enabled). It complements the focused 3-node suites.

### 5. Raft Safety Tests (`test_raft_safety.adb`)

One test per defect found while moving the protocol to the
[SPARK core](spark.md#bugs-found-while-moving-to-the-core). Each fails on the
code that had the defect.

| Test | What it checks | Paper reference |
|------|----------------|-----------------|
| **Conflicting suffix is removed** | A conflicting entry goes away with all that follow it | §5.3 AppendEntries rule 3 |
| **Empty log candidate loses** | A node without entries cannot win against committed ones | §5.4.1 |
| **Old vote is not counted** | A vote given in an earlier term does not count | §5.2 |
| **One vote after step down** | Stepping down in the same term does not free the vote | §5.2 |
| **First entry needs majority** | Entry 1 held by 2 of 4 nodes is not committed | §5.3 rule 5 |
| **Old append response is ignored** | A response to a request of an earlier term commits nothing | §5.3 |
| **Old snapshot does not rewind** | A delayed snapshot leaves the commit index alone | §7 |
| **Incomplete snapshot is refused** | A lost chunk prevents installation | §7 |
| **Mixed snapshots are refused** | Chunks of two snapshots are not put together | §7 |
| **Full pending table is busy** | A retried command is not logged twice | book §6.3 |
| **Replaced command is not confirmed** | A command overwritten by another leader is not reported as committed; its retry is executed | book §6.3 |
| **New leader commits old entries** | Inherited entries commit without waiting for a client | §8 |

### 6. Raft Random Tests (`test_raft_random.adb`)

Clusters of 3, 4 and 5 nodes, 60 runs each of 6,000 random steps: messages lost,
duplicated and reordered, nodes cut off, election timeouts at any time, client
commands, compaction with small thresholds, snapshots in several chunks. Seeds
are fixed, so a failure can be replayed.

After **every step**:

- at most one leader per term;
- terms and commit indices never go back, a vote never changes within a term;
- two nodes that applied the same number of entries have the same state.

At the end the network is repaired and every node must catch up. Nodes do not
lose their memory in these runs: restarts are not covered, see
[known limits](spark.md#known-limits).

## Coverage matrix

Legend: ✅ covered · 🔶 partial · ❌ not covered

| Topic | § | Status | Tests / notes |
|-------|---|--------|---------------|
| Server states (follower / candidate / leader) | 5.1–5.2 | ✅ | State tests |
| Term monotonicity | 5.1 | ✅ | Random tests, after every step |
| Step down on higher term | 5.1 | ✅ | `Test_Step_Down_On_Higher_Term` |
| Step down on equal leader term (AppendEntries) | 5.2 | ✅ | `Test_Step_Down_On_Equal_Term_AppendEntries` |
| RequestVote semantics | 5.2 | ✅ | Protocol tests |
| RequestVote `lastLogIndex` vs paper | 5.4 | ✅ | `Test_RequestVote_LastLogIndex_Uses_Upper_Bound` |
| Election restriction (log up-to-date) | 5.4 | ✅ | `Test_Up_To_Date_Candidate_Wins_Vote` |
| AppendEntries / heartbeat | 5.3 | 🔶 | Reject paths + replication; no dedicated heartbeat-timeout test |
| Log conflict truncation | 5.3 rule 3 | ✅ | `Test_Conflicting_Suffix_Is_Removed`, random tests |
| Leader commit index advancement | 5.3 rule 5 | ✅ | `Test_Leader_Commit_After_Majority_Replication` |
| Split vote / randomized timeout | 5.2 | ✅ | `Test_Split_Vote_Eventually_Elects_Leader` |
| Membership changes | 6 | ❌ | Out of scope |
| Log compaction / snapshots | 7 | ✅ | `Test_Raft_Compaction` (local compact, lagging follower, commands in flight) |
| State persistence | — | ❌ | `Test_Storing_State` exists but is not registered in the suite |

## Bugs found and fixed by tests

### Vote granted without log up-to-dateness (§5.4)

The **Up-to-date candidate wins vote** test exposed a deviation from §5.4: the first vote in a term was granted without comparing the candidate's log to the receiver's log. The vote handler in `src/raft-node.adb` was corrected to:

1. Reject if the server already voted for a different candidate in the same term
2. Apply the log up-to-dateness check before granting any vote
3. Send `voteGranted = false` without updating `votedFor` when the candidate is outdated

### Candidate ignored equal-term AppendEntries (§5.2)

The **Step down on equal term AppendEntries** test required a fix in the candidate state handler: when a candidate receives `AppendEntries` with `leaderTerm >= currentTerm`, it must convert to follower (paper §5.2). Previously only strictly higher terms in `Check_Request_Term` triggered a step-down.

### RequestVote `lastLogIndex` and re-election (§5.2, §5.4)

The **Raft Leader Election** integration test exposed two related bugs that prevented re-election once nodes had replicated log entries:

1. **`Start_Election_Entering_Candidate_State`** sent `Log_Upper_Bound_Strict` (next free slot) and read the term from that empty slot, so `RequestVote` carried wrong `lastLogIndex` / `lastLogTerm`.
2. **`Candidate_Log_Is_Up_To_Date`** compared the candidate's `lastLogIndex` against the receiver's upper bound instead of the receiver's last entry index, so equal logs were incorrectly rejected.

Both were corrected in `src/raft-node.adb`. Candidate election timeouts also reset vote-response arrays before restarting an election.

### Stale heartbeats and post-partition sync (§5.2, §5.1)

The **Network partition leader availability** test exposed that followers reset their election timer on **every** `AppendEntries` RPC, including those rejected because `leaderTerm < currentTerm`. That prevented reconnected nodes (with higher terms from isolated elections) from ever timing out and realigning with the majority.

Fixes in `src/raft-node.adb`:

1. Reset the election timer only for `AppendEntries` with `leaderTerm >= currentTerm` (current leader per §5.2).
2. Reset the election timer on `RequestVote` only when a vote is **granted** (not on every request).
3. Step down on `AppendEntries` / `RequestVote` **responses** whose `term` is greater than `currentTerm` (§5.1).

After reconnect, the test now asserts that **all 5 nodes** share the same term, commit index, and last log index.

## Known implementation gaps (documented by tests)

None has a dedicated test. See the [known limits](spark.md#known-limits) (no
persistence, sessions local to the leader).

## Adding new tests

1. Prefer `TestRaftSystem` with 3 nodes and silent debug (`No_Debug`) for fast, readable tests.
2. Call `Initialize_System` at the start of each test; never hold a `Get_Node` access across re-initialization.
3. For RPC rules, use `Inject_Message`. For end-to-end flows, use `Elect_Leader`, `Send_Client_Command`, and `Run_Steps`.
4. Register new routines in the appropriate `Register_Tests` and add the suite to `tests/src/raft_test_suite.adb`.
5. Update this document and the coverage matrix when adding paper-backed tests.

### Suggested next tests (paper gaps)

| Proposed test | Paper target |
|---------------|--------------|
| Heartbeat resets election timer (follower does not start election) | §5.2 |
| Re-enable `Test_Storing_State` for persistence | — |

## Source files

| File | Role |
|------|------|
| `tests/src/testraftsystem.ads` / `.adb` | In-memory cluster harness |
| `tests/src/test_raft_states.ads` / `.adb` | State and election tests |
| `tests/src/test_raft_protocol.ads` / `.adb` | RPC and safety tests |
| `tests/src/test_raft_safety.ads` / `.adb` | Regression tests of safety defects |
| `tests/src/test_raft_random.ads` / `.adb` | Random cluster runs with safety checks |
| `tests/src/test_raft_compaction.ads` / `.adb` | Log compaction and InstallSnapshot tests |
| `tests/src/test_message_buffer.ads` / `.adb` | Message buffer unit tests |
| `tests/src/test_raft.ads` / `.adb` | Integration stress test |
| `tests/src/raft_test_suite.adb` | AUnit suite registration |
| `tests/src/tests_raft.adb` | Test runner main program |

## References

- [raft.pdf](raft.pdf) — Raft extended paper (Figure 2: rules, Figure 3: safety properties)
- [conception.md](conception.md) — AdaRaft design (external timers, message loop)
- [spark.md](spark.md) — SPARK verification of the message buffer
