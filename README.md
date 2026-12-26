# AdaRaft

[![SPARK status](doc/spark_badge.svg)](doc/spark_status.md)

A cluster of servers is useful only when the machines **agree on one ordered history of changes**. Disks fail, processes crash, and links drop independently. Without a shared rule for what happened, and in which order, replicas drift and clients see different worlds.

**Consensus** is that rule. A quorum of servers elects a leader, replicates a log, and commits an entry only when a majority holds it. The cluster keeps serving while a minority is down, and every replica applies the same sequence. [Raft](https://raft.github.io/) makes this protocol understandable: leader election, log replication, and a commit rule based on majorities.

AdaRaft implements Raft in **Ada**, as a study in reliable software. The decisions that keep a cluster safe — votes, majorities, log replication, commit, compaction, and snapshot install — are written as SPARK units and **proved**, one node at a time ([status](#spark-verification-status)). The code around them is checked by **deterministic tests**: time and messages stay under explicit control, so split votes, partitions, and snapshot catch-up replay the same way on every run. Proof and tests cover different layers of the same claim: the cluster keeps one history.

This began as a holiday project. The design order is intentional: pin protocol edge cases with reproducible tests and proof, then add real I/O. Networked **examples** (UDP inter-node RPC, a sync TCP client API) sit on top of that core.

---

## Why consensus matters

A cluster keeps a consistent log only when its nodes agree. Consensus is the pattern behind configuration stores (etcd, Consul), coordination services, and the metadata layers of many distributed databases.

The payoff is a **single source of truth** across replicas, **continued service** while a minority of nodes is down, and **one ordered history** that every replica applies.

| Domain | Typical need |
|--------|----------------|
| Configuration & naming | Membership, service discovery, feature flags |
| Coordination | Locks, job leadership, workflow checkpoints |
| Control planes | One ordered admin log applied on every replica |
| Distributed data | Metadata for databases and storage systems |
| Embedded / edge | Small quorums (3–5 nodes) that must outlive unit or link loss |

---

## Why Ada?

Ada was designed for long-lived, safety-sensitive systems: avionics, rail, space, finance, industrial control, lifts. Its culture is **readable code, strong typing, contracts, and review-friendly structure** — properties that help when a state machine is subtle. Raft is usually written in Go or Java; AdaRaft uses Ada so that the same habits apply to consensus.

AdaRaft is tiny compared with those industrial codebases, and follows the same habits:

- **Explicit structure** — roles, message types, and log indices live in the type system.
- **Review-friendly flow** — follower → candidate → leader paths and snapshot install are traceable.
- **Contracts** — preconditions and postconditions state what a unit promises.
- **A path to proof** — SPARK is Ada with a subset and a prover. The Raft decisions are [proved with SPARK](doc/spark_status.md); the code that calls them is tested.
- **One language for core and tests** — implementation and validation stay aligned.

The goal is a consensus core small enough to prove in part, test thoroughly, and review. That is Ada’s correctness culture applied to a distributed protocol.

Client–server communication and performance are still being tuned. The examples folder is the first networked implementation: stress throughput and process hardening are still open work.

---

## A culture of reliable software

Correctness here is a habit. Two complementary methods validate the protocol: **proof** for the safety rules that can be stated as contracts, and **deterministic tests** for the state machines, message orders, and cluster scenarios that sit above those rules.

### Proof

SPARK / GNATprove checks that key units are free of run-time errors and that their contracts hold. The core is `Raft.Rules` (majorities, terms, votes), `Raft.Log_Core` (AppendEntries, commit, compaction, snapshot install) and `Raft.Bounded_Log` (storage). `Raft.Snapshot_Transfer`, `Raft.Sessions`, and `Message_Buffer` come on top. `Raft.Node` calls these units; it is tested, not proved, and proofs are about one node at a time, not the whole protocol.

Reproduce with `./prove.sh`. Current coverage is in the [status section](#spark-verification-status) below, and in [doc/spark.md](doc/spark.md).

### Deterministic tests

Consensus bugs hide in timing: split votes, stale leaders, partitions, log gaps, snapshot catch-up. Wall-clock tests make those painful to reproduce.

AdaRaft keeps **time and messaging under explicit control**:

| Mechanism | Effect |
|-----------|--------|
| External timers | Election and heartbeat counters stepped per **epoch** — no sleeping in tests. |
| Message buffer | RPCs queued and delivered in a chosen order; partitions simulated cleanly. |
| Protocol-first tests | Behaviour mapped to Raft **Figure 2** before exhaustive I/O error paths. |
| Layered coverage | Units, isolated RPCs, 3-node scenarios, compaction, 1000+ command runs, 11-node stress. |

**60 tests** at last count (states, protocol, safety, random scenarios, log storage, compaction, system runs). The in-memory hub is deliberate: edge cases stay reproducible. **examples/** add real UDP/TCP on top; load and ops hardening are still open work — see [examples/doc/scheduling_and_priorities.md](examples/doc/scheduling_and_priorities.md).

Details: [doc/tests.md](doc/tests.md), [doc/conception.md](doc/conception.md).

---

## SPARK verification status

The figures below are generated from the prover's report by `./spark_status.py`,
which publishes nothing if a single check is unproved.

<!-- SPARK-STATUS:BEGIN (generated by ./spark_status.py) -->
**6 units proved: 561 checks, 0 unproved, 0 justified by hand, 0 assumed.** They make up 22% of the core library code (network code excluded). The rest, including `Raft.Node`, is tested, not proved.

| Proved unit | What is proved | Checks |
|---|---|---:|
| `Message_Buffer` | Bytes come out in the order they went in, none lost or altered | 121 |
| `Raft.Bounded_Log` | Append, overwrite and compaction keep all other retained entries | 66 |
| `Raft.Log_Core` | AppendEntries never touches a committed entry; the leader commits only with a majority; compaction loses no entry the snapshot does not cover; an installed snapshot never moves the commit index back | 165 |
| `Raft.Rules` | Strict majorities, at most one vote per term, terms and follower commit index never go back | 78 |
| `Raft.Sessions` | A command waiting or remembered for a client is never taken as new | 59 |
| `Raft.Snapshot_Transfer` | Received chunks leave no gap and never come from two snapshots | 72 |

Each proved unit is also free of run-time errors (overflow, bad index, failed
range check) when its preconditions hold. Reproduce with `./prove.sh`.
Full status: [doc/spark_status.md](doc/spark_status.md).
<!-- SPARK-STATUS:END -->

### What this means for you

| Part | Units | Status |
|------|-------|--------|
| **Core** — Raft decisions | `Raft.Rules`, `Raft.Log_Core`, `Raft.Bounded_Log` | proved |
| **Additional** — around the core | `Raft.Snapshot_Transfer`, `Raft.Sessions`, `Message_Buffer` | proved |
| **Glue** — reads messages, calls the units above, sends answers | `Raft.Node`, `Raft.Snapshot`, `Raft.Log_Storage`, `Raft.Messages` | tested |
| Client library and network | `Raft.Client`, `Raft.Comm`, `Communication.*` | tested or used by the examples, not proved |

**Not proved:**

- that the glue calls the proved units correctly: this relies on tests, including
  random cluster runs with lost, duplicated, and reordered messages;
- the protocol as a whole: proofs are about one node, not about all nodes
  together over any message order;
- progress: that a leader is eventually elected, or a command eventually commits.

**Known limits, whatever the proofs say:**

- **nothing is saved to disk**, so a node that restarts empty can break Raft's
  guarantees;
- after a leader change, a retried client command may be executed twice.

This is a proof of selected units, not a certification of the library. Details:
[what is proved](doc/spark.md#what-is-proved),
[what is not](doc/spark.md#what-is-not-proved),
[known limits](doc/spark.md#known-limits).

---

## Who this is for

**Good fit**

- Learning Raft with readable Ada code
- Ada teams exploring replicated state without a foreign runtime
- Contributors who want to pin corner cases before fighting production I/O

**Poor fit**

- Drop-in replacement for etcd, ZooKeeper, or Consul today
- Heavy client load or full production ops out of the box

---

## What works today

- [X] Raft roles (follower / candidate / leader), election, replication
- [X] **Shifted log** (`Raft.Log_Storage`) — bounded physical slots, unbounded logical indices
- [X] Log compaction + `InstallSnapshot` (including application state in snapshots)
- [X] Optional post-compact **log retention** for follower catch-up
- [X] Application state hook (`Apply_Command`, snapshot/restore)
- [X] Deterministic test harness (epochs, buffer, partitions, node reset)
- [X] Client path in **examples** (register, send, reconnect, watchdog; session expiry)
- [X] Examples transport (UDP Raft, TCP client API)
- [X] Cluster audit / metrics export (unified view of nodes)
- [ ] High-volume client and replication tuning
- [X] Raft decisions proved in a SPARK core (see [status](#spark-verification-status))
- [ ] SPARK coverage of the code around the core

Core Raft through **log compaction (§7)** is implemented. **Membership changes** are not.

Integrating your own commands, log tuning, and snapshots: [doc/library_api.md](doc/library_api.md).  
Client wire protocol and CLI: [examples/doc/client_api.md](examples/doc/client_api.md).

---

## Quick start

Requires GNAT, [Alire](https://alire.ada.dev/), and AUnit.

```bash
cd tests
eval "$(alr printenv)"
gprbuild -P tests_raft.gpr
./bin/tests_raft
```

Expect **60** routines, zero failed assertions.

> **Note:** `alr build` in `tests/` may fail on dependency resolution; `gprbuild` after `alr printenv` is the supported path — [doc/tests.md](doc/tests.md).

Examples cluster:

```bash
cd examples
./launch.sh start
./bin/raft_client -c cluster.toml --name client send 42
```

---

## Architecture in brief

```
  Client command  →  Leader  →  AppendEntries  →  Followers
                         ↓
              Apply committed entries to application state
                         ↓
              Compact log (snapshot + optional retention)
                         ↓
              InstallSnapshot when a follower is behind
```

Tests use a **local message hub** and **epoch timers**. The replicated log is a **`Shifted_Log`**: logical indices grow; compaction advances `Base` within `MAX_PHYSICAL_INDEX` (100) physical slots.

Your application extends `Raft.State_Machine.Application_State` and registers it with `Create_Machine`. See [doc/library_api.md](doc/library_api.md) and the sample in `tests/src/test_raft.ads`.

---

## Status and production use

**Research / learning quality** — useful for study, prototypes, and controlled environments; **not production-ready as shipped**.

- Deterministic tests use an in-memory hub; **examples/** add network I/O
- Client sessions expire after inactivity; high concurrent load can still stall the leader
- APIs and on-disk layouts may change

**AdaRaft is not hardened.** No warranty under real partitions, clock skew, disk loss, misconfiguration, or hostile clients. Trust in the field comes from pilots, ops layers, and feedback loops — we welcome that, without promising enterprise support.

| Staged use | Rationale |
|------------|-----------|
| Ada-only prototypes | Replicated config/state without another language runtime |
| Labs & HIL benches | Validation style already matches deterministic tests |
| Edge (careful) | Small quorum + strong typing, if you own persistence and transport |
| Teaching & SPARK experiments | Readable core, extensible tests |
| Stepping stone | Prove protocol in Ada, harden transport and ops from learnings |

For most production teams, **etcd, ZooKeeper, or Consul** remain the pragmatic default. AdaRaft is a **core to stress in tests**, then wrap with the layers below.

| Layer | Usually still required |
|-------|--------------------------|
| Transport | TLS, timeouts, backpressure |
| Persistence | Durable log, snapshots, recovery, backups |
| Operations | Monitoring, alerts, runbooks |
| Deployment | Quorum sizing, rolling restarts, secrets |
| Client API | Retries and idempotency (basic here; not load-hardened) |
| Security | Peer and client authentication, audit |
| Testing | Chaos, load, upgrades, disaster recovery |
| Verification | Review, fuzzing, formal methods beyond current SPARK |

---

## Documentation

| Document | Content |
|----------|---------|
| [doc/conception.md](doc/conception.md) | Design and data structures |
| [doc/library_api.md](doc/library_api.md) | Commands, app state, log, snapshots |
| [doc/tests.md](doc/tests.md) | Test harness and paper mapping |
| [doc/spark_status.md](doc/spark_status.md) | SPARK verification status and coverage |
| [doc/spark.md](doc/spark.md) | What is proved, what is not, how to extend it |
| [doc/other_implementations.md](doc/other_implementations.md) | Related work |
| [examples/doc/client_api.md](examples/doc/client_api.md) | TCP client API |
| [examples/doc/scheduling_and_priorities.md](examples/doc/scheduling_and_priorities.md) | Load and task scheduling |

Code style (GNAT `-gnaty`, `gnatpp`): [doc/style.md](doc/style.md).

---

## Roadmap

No fixed dates — possible directions:

- [x] Cluster audit / metrics export
- [ ] Refine the client - server communication and pipeline
- [ ] Membership changes
- [ ] Pre-vote and replication tuning
- [ ] Durable persistence for log and snapshots
- [ ] High-volume scheduling improvements
- [x] SPARK core for the Raft decisions
- [ ] More SPARK coverage (`Raft.Node`, `Raft.Snapshot`)

---

## License

MIT OR Apache-2.0 WITH LLVM-exception (see `alire.toml`).

## Changelog

- **2024-08-15** — Raft system testing (clearer tests)
- **2026** — Log compaction, `Shifted_Log`, application state machine, post-compact retention, long-run tests; examples TCP client API, session expiry, watchdog, overload handling
- **2026-12** — Raft decisions moved to a proved SPARK core; twelve protocol defects fixed ([list](doc/spark.md#bugs-found-while-moving-to-the-core)). The message format between nodes changed: upgrade all nodes together
