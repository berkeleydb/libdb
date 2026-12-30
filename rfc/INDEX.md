# RFC index

The register of libdb design proposals. See [`README.md`](README.md) for the
process. Status: Draft · Accepted · Rejected · Superseded · Implemented.

| # | Title | Status | Type |
|---|-------|--------|------|
| [0001](0001-adaptive-lsm.md) | Adaptive LSM access method (HanoiDB + segment-policy, Bitcask, index-in-WAL) | Draft | Prospective |
| [0002](0002-buffer-swip-aio.md) | Scalable buffer access: tagged swip, optimistic descent, async I/O | Draft | Prospective |
| [0003](0003-ssi-serializable-snapshot-isolation.md) | Serializable Snapshot Isolation (SSI): `DB_TXN_SERIALIZABLE` flag, rw-antidependency detection (`DB_TXN_SNAPSHOT` remains plain SI) | Implemented | Normative |
| [0004](0004-funnel-sparse-hash.md) | Funnel-sparse HASH: bounded-probe overflow cascade, sparsehash-dense pages, sparsemap free-space | Draft | Prospective |
| [0005](0005-row-level-conflict-tracking.md) | Optional row-level (key-level) SSI conflict tracking instead of page-level (false-abort reduction) | **Rejected** | Analysed |
| [0006](0006-chain-replicated-wal-multi-master.md) | Chain-replicated WAL as a shared log: multi-master, scale-out HA (CORFU/Tango/chain replication; log-order certification reusing SSI) | Draft | Prospective |
| [0007](0007-optimistic-read-validation.md) | Optimistic read-path page validation, removing the shared pin refcount from reads (LeanStore/OLC adapted to multi-process) | Draft | Prospective |
| [0008](0008-scalable-wal-append.md) | Scalable WAL append: shrinking `__log_put`'s critical section (P5) — PostgreSQL WAL insertion locks, InnoDB 8.0 `link_buf`, Aether consolidation array | Draft | Analysed |
| [0009](0009-wal-backpressure.md) | WAL backpressure at the API boundary: bound the append-vs-durable lag and report saturation (RFC 0008 design D3) | Draft | Prospective |
| [0010](0010-global-invariants.md) | Global invariants across subsystems: the A-series partial orders the lock-order checker encodes, and the G-series gap register | Accepted | Normative |
| [0011](0011-test-coverage-gaps.md) | Test-coverage gaps that let shipped defects through (G12-G15): scaling shape, configure-option sweep, runtime-flag behaviour | Accepted | Normative |
| [0012](0012-locker-alloc-scaling.md) | `mtx_locker_stripe[0]`: the locker-allocation latch | Draft |
| [0013](0013-cross-engine-campaign.md) | Cross-engine benchmark campaign: plan for review | Draft |
| [0014](0014-typed-data-and-constraints.md) | Typed data and constraints: a codec socket ("modem") and a constraint layer, configure-time optional | Implemented (Phases 0–1), opt-in `--enable-typed`; see [inclusion evaluation](0014/INCLUSION-EVALUATION.md) |
| [0015](0015-multicore-scalability.md) | Multi-core scalability audit: every serialisation point, and the order to remove them | Draft |
| [0016](0016-rust-zig-bindings.md) | Rust and Zig language bindings: idiomatic, zero-copy-capable API shims over the C library, with native-format docs and tests | Draft |
| [0018](0018-repmgr-tls.md) | TLS 1.3 with mutual authentication on every Replication Manager connection (OpenSSL 3.x, optional `--enable-tls`/`-Dtls=enabled`, off by default) | Draft | Normative
| [0019](0019-key-provider-and-verifier.md) | Key providers, a salted verifier, and TPM-backed key storage: remove the cleartext password from the region (PBKDF2-HMAC-SHA256 verifier), add a key-provider vtable (password/key-file/TPM 2.0), DEK/KEK key wrapping for rotation. Page cipher unchanged (AEAD is future) | Draft | Normative |
| [0020](0020-soname-bump.md) | Bump the soname to `libdb-2026.1` for the handle-layout change (A1); the versioning rule for ABI breaks on master | Implemented | Normative |
| [0021](0021-transient-cursor-cache.md) | Per-thread transient-cursor cache: reuse `DB->get`/`put`/`del` transient cursors from process-local thread state, removing the cursor-queue partition mutex from the common path (O-D1) | Draft | Normative |
| [0022](0022-meta-page-alloc-nta.md) | Page allocation as a nested top-level action: release the `PGNO_BASE_MD` meta lock before commit (ARIES NTA; reuses the existing `__db_pg_alloc`/`__db_pg_free` records, no log-format change) | Draft | Normative |
| [0023](0023-ssi-multilevel-conflict-detection.md) | SSI cross-leaf write-skew miss — **Withdrawn**: diagnosed as a plain bug and fixed directly (no design/format change); kept as a postmortem | Withdrawn |
| [0024](0024-runtime-fault-injection.md) | Runtime fault injection as a DST layer: netns + tc netem, libfiu, libdirectio, libumem and FAINT on one Linux host, for single-node, HA and XA scenarios with ack-log oracles | Draft |
| [0025](0025-cbmc-coverage.md) | Expand CBMC coverage: election winner selection, vote tally, majority intersection, ack-policy durability, btree prefix decompression, queue record arithmetic, log header and region-allocator size checks | Draft |

<!-- Add a row per RFC. Keep the number 4-digit zero-padded and monotonic. -->

## Cross-subsystem design notes

Normative notes about the composition of already-shipped subsystems (not
proposals). See [`README.md`](README.md) § "Cross-subsystem design notes".

| Note | Status | Subject |
|------|--------|---------|
| [`rfc/0010-global-invariants.md`](../rfc/0010-global-invariants.md) | Normative | Global invariants across the lock manager (+SSI), txn region, mpool/MVCC, WAL, checkpoint, failchk, recovery, rsnap and cursor sharding — at a checkpoint, at a crash, at a region re-attach; the global lock order; the dangerous subsystem pairs; audit coverage and named gaps |
