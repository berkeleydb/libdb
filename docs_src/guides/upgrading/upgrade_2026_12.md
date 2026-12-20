---
title: "Upgrading to libdb 2026.12"
api-name: "Upgrading to libdb 2026.12"
---
## Upgrading to libdb 2026.12

libdb 2026.12 is a regular release from `master`. It is the first release at **compatibility level 2026.1**: the shared library is now `libdb-2026.1.so`, and a 2026.1 process does not join an environment created by an earlier release. Databases and log files do not change. Before you upgrade, read [Upgrading to compatibility level 2026.1](upgrade_compat_2026_1.md). It describes the relink and the region recreation, which take a few minutes.

The 2026.10.7 long-term support line stays at level 2026.0. The two corruption fixes below are backported to it for its next patch release (#286).

### What you must do

1. **Relink** against `libdb-2026.1` (`-ldb-2026.1`).
2. **Recreate the environment's region files.** Shut down every process, run recovery with the old release (or confirm a clean close), and remove the region files (`__db.0*`), but **not** the databases or the logs. Then open the environment with 2026.12.

### Build signatures

The region signature changes on every platform. Two changes in this release grow structures that the signature covers: TLS for replication adds a method to `DB_ENV` (#241), and encryption keys move out of the region (#243). The level change already stops a 2026.0 process from attaching (`BDB1538`), and that check runs before the signature check.

| Platform (default `configure`) | 2026.10.8 | 2026.12 |
| --- | --- | --- |
| Linux x86_64 (Debian 12, gcc) | `0x841f4ea8` | `0x65f477f8` |
| Linux aarch64 (Debian 12, gcc) | `0x10ccbca0` | `0x47b3b2d0` |
| FreeBSD x86_64 (14.5, clang) | `0x56a06689` | `0x71b97199` |
| FreeBSD aarch64 (14.5, clang) | `0x56a06689` | `0x71b97199` |

### Data-corruption fixes

The first two are in every Berkeley DB 5.x and libdb release before this one, and are backported to the 2026.10.7 LTS line (#286).

- **Hash with sorted duplicates: an abort could corrupt a page** (#282, PR #283). When a second value is added to a hash key whose single value is 1 to 7 bytes long (a 4-byte integer, say) on a nearly full page, libdb moves the key's values to an off-page duplicate page. If the transaction then aborted, or recovery undid it, the restored value was written 2 bytes too far into the page and overwrote the next key's header. `db_verify` reports `item N has bad type`, and the key's values are lost. A database that has this damage needs a salvage dump (`db_dump -r` or `-R`) and a reload; the fix stops new damage but does not repair old pages. Test: `test/db/run_hash_offdup_undo.sh`.
- **Btree: concurrent writers could put a key on the wrong page** (#280, PR #285). After a put split a full page, it searched again for the insert position, starting at the parent of the page it had split rather than the root. That parent is not locked by then, and if another thread split it first, the put could land on a leaf that does not cover the key. A later `DB->get` of that key returned `DB_NOTFOUND`, although a cursor walk still returned it, and `db_verify` reports `last item on page sorted greater than parent entry`. It needs several threads writing one btree; small pages make it far more likely. Test: `test/db/run_bt_split_restart.sh`.
- **A compressed btree item could be read past its end** (#264). The default decompressor read lengths from a damaged or truncated compressed item before checking them, and could copy about 4 GB. It now returns an error. Fixed in 2026.10.7.3 too.

### Other fixes

- **Replication: an election could choose a site with older data** (#266). Fixed in 2026.10.7.3; see [its upgrade note](upgrade_2026_10_7_3.md).
- **SSI (`DB_TXN_SERIALIZABLE`) missed some write skews** (#257), and recorded an abort while dirtying a page as an error message (#261). Fixed in 2026.10.7.2 and 2026.10.7.3.
- **Encryption IVs came from a Mersenne Twister** (#233). An observer of 624 IV words could predict every later one. IVs now come from the operating system's random number generator.
- **A hash split or merge of a pre-4.6 page could leak a page pin and a bucket lock** if sorting the page failed (#232).
- **A btree put over a fully deleted duplicate set kept the old key's bytes** with a comparator that equates different keys (#244).
- **Recovery of a transaction with many lockers could fail** (`recd015`) when a locker stripe ran out (#255).
- **Valgrind reported 24 bytes still reachable** at exit in any program that opened a database in an environment (#281, PR #284).
- **macOS arm64: two processes contending on one environment could panic** in the hybrid mutex (#226). On Darwin the blocking path now polls instead of waiting on a process-shared condition variable.
- **`configure` now recognises Linux aarch64** (#249). `--build` is no longer needed there.

### New

- **TLS 1.3 for the Replication Manager** (RFC 0018, #241), with mutual authentication, built with `--enable-tls`. Without TLS, replication traffic is still sent in the clear; see `DB_ENV->repmgr_set_tls`.
- **The encryption password is no longer written to the region** (RFC 0019, #243). With a file-backed region (the default) it used to stay on disk in the clear after every process exited. The region now holds a salted verifier, and a process that joins with the wrong key is refused. Every process already supplied the key before `DB_ENV->open`, so applications need no change. New key sources: a key file (`DB_ENV->set_encrypt_keyfile`), a TPM 2.0 (`--enable-tpm`, `DB_ENV->set_encrypt_tpm`), and an application callback (`DB_ENV->set_encrypt_provider`). `db_keytool` creates key files and TPM key blobs.
- **A per-thread cache of transient cursors** (RFC 0021, #238). `DB->get` and `DB->put` without a cursor reuse one instead of taking the handle's cursor-queue mutex: 1.08× at 1 thread, 1.53× at 64 and 2.81× at 96 threads on non-transactional reads (`test/bench/CURSOR-CACHE-RESULTS.md`). `DB_NO_CURSOR_CACHE` in the environment turns it off.

### Tests and tooling

New test suites: an XA harness that needs no Tuxedo (#240, which also fixes three XA defects: an XA commit did not flush the log, an in-doubt branch found after a crash could be listed but not committed or rolled back, and committing such a branch could crash), adversarial group-commit tests (#237), runtime fault injection (RFC 0024, #259), CBMC proofs of the election comparator, the compressed decoder and the ack policy (RFC 0025, #263), the TCL core suite on every pull request (#254), and five test/db runners that now pass on FreeBSD (#287).

Removed: the `DB_TXN_LATCH_SPLIT` and TAS-backoff environment switches, which had no effect (#253). Setting them now does nothing and prints nothing.

### Known issues

- **RFC 0017 hash concurrency (#225) is not in this release.** Review found that it can corrupt a database during a compaction that aborts. It stays in review.
- **Bulk inserts into a small cache are still slow (R3).** Since 2026.10.6, when the cache holds only recently used pages, every allocation scans the whole buffer table. A queue bulk load into a 4 MB cache runs at about 0.05× of Berkeley DB 5.3.28. A fix (#236) makes it 34× faster, but it slowed in-memory database open and close by up to 16× in the release benchmark, so it is not in this release. A larger cache avoids the problem.
- **FreeBSD: a process-shared mutex cannot be locked by a process that attaches after every process that had the region mapped has exited** (KNOWN-ISSUES B3). Keep one process attached, or set `kern.ipc.umtx_vnode_persistent=1`.
