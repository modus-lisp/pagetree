# pagetree

> Working name — rename freely.

A **pure Common Lisp, dependency-free, embedded persistent key-value store**: a
copy-on-write B+tree over a paged block device, with an in-Lisp buffer cache and
crash-atomic commits. **No FFI, no `sb-posix`, no mmap** — the only platform
contact surface is a tiny block-device protocol you implement (file-backed on
SBCL/Linux today; a disk driver on [modus](#) tomorrow).

Built for `cl-consensus`'s UTXO store and for modus on Raspberry-Pi-class hardware
(4–8 GB RAM, SSD), where the RAM-bounded buffer cache and compact ordered storage
matter — and where C libraries (LevelDB/LMDB/RocksDB bindings) are simply
unavailable.

```lisp
(asdf:load-system "pagetree")

(let ((db (pagetree:open-store "/path/chain.pt" :cache-bytes (* 512 1024 1024))))
  (pagetree:with-write-txn (txn db)
    (pagetree:tput txn key coin))        ; byte vectors
  (pagetree:with-read-txn (txn db)
    (pagetree:tget txn key))             ; → val | nil
  (pagetree:close-store db))
```

## Why not LevelDB/LMDB/RocksDB?

They're C libraries reached through CFFI — they need a Linux ABI (`dlopen`/libc).
modus is a Lisp OS, not a Linux ABI, so there's nothing to bind to. And the current
`mmap`-based store is itself SBCL-on-Linux-only. So: pure CL, our own.

## Design

Three layers; only the bottom is platform-specific:

- **Layer 0 — block device:** ~5 ops (`read-page`/`write-page`/`sync`/`grow`/
  `page-count`) over fixed-size pages. File / in-RAM / modus backends.
- **Layer 1 — pager + LRU buffer cache:** RAM-bounded (the hardware knob), dirty
  tracking, free-page allocator.
- **Layer 2 — copy-on-write B+tree + KV API:** double-buffered meta pages give
  **crash-atomic commit with no WAL** — modified pages go to free space, commit is
  one atomic meta swap.

Correctness is proven the way `secp256k1-fast` is: a **differential oracle** — random
op sequences checked against an in-RAM reference model, fault-injection crash tests,
and (for cl-consensus) a byte-identical UTXO set-digest vs the existing store.

See [PLAN.md](PLAN.md) for the full design.

## Status

Design / scaffolding. Implementation in phases (see PLAN.md).
