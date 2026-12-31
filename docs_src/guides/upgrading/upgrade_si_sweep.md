---
title: "Upgrading: new region files for the serializable read fixes"
api-name: "Upgrading: new region files for the serializable read fixes"
---
## Upgrading: new region files for the serializable read fixes

The first `master` release after 2026.12.26 changes the lock region. **The shared-memory region files must be re-created.** Databases, logs, `db.h`, the handle sizes and the library name do not change.

A process of the new release refuses to join an environment that an older release created, and the other way round, with `DB_VERSION_MISMATCH`. To move an environment:

1. shut down every process that uses it, including utilities such as `db_stat`;
2. run recovery with the **old** release (`db_recover`, or open with `DB_RECOVER`), or confirm that the environment was closed cleanly;
3. remove the region files with the old release (`DB_ENV->remove()`), but **not** the databases, the logs, or a `__db_keys` file;
4. open the environment with the new release.

### What changes for `DB_TXN_SERIALIZABLE`

- A read-only serializable load no longer fails with `BDB4525 Unable to allocate memory for transaction detail`, with the default limits, after `DB_ENV->lock_stat(DB_STAT_CLEAR)`, or on a machine with many CPUs.
- Its speed no longer drops as `DB_ENV->set_lk_max_objects()` is raised.
- An environment with one lock partition (`DB_ENV->set_lk_partitions(1)`, and the default on a machine with one CPU) no longer panics with `BDB2047 Freeing locker with locks` when several threads run serializable transactions.
- `DB_STAT_CLEAR` keeps `st_locks`, `st_lockers`, `st_objects` and their initial values. They are the numbers allocated, and were set to zero before.
- In the `db_stat -c` output, `SSI committed-reader SIREAD markers live` is reported against the count at which the next sweep runs, and no longer against an eighth of the lock objects. An alarm on that percentage needs to change: see the deployment health section of the Programmer's Reference.
