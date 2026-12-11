# ocaml-itch

A parser for NASDAQ TotalView-ITCH 5.0 and a per-symbol order book rebuilder, in OCaml
with Jane Street's `Core`.

ITCH is the binary feed NASDAQ uses to publish every order event: adds, executions,
cancels, deletes, replaces and trades. Replaying it lets you reconstruct the full limit
order book for any stock at any nanosecond of the day.

Real NASDAQ data from Dec 30, 2019, replayed to noon:

```
$ itch book 12302019.NASDAQ_ITCH50 -at 12:00:00 -symbol AAPL -symbol SPY -depth 5
book as of 12:00:00.000000000
134,508,460 messages in 3.17s (42.4M msg/s), 35,331 orders still open

SPY  trades 24,195  volume 3,377,567  vwap 321.4472  last 321.4700
   bid qty        bid | ask        ask qty
       875   321.4600 | 321.4700   1,173
     1,000   321.4500 | 321.4800   1,300
     2,056   321.4400 | 321.4900   1,300
     1,200   321.4300 | 321.5000   1,700
     1,900   321.4200 | 321.5100   3,000

AAPL  trades 33,745  volume 3,190,216  vwap 287.9679  last 290.4700
   bid qty        bid | ask        ask qty
       200   290.4500 | 290.4900   100
       100   290.4400 | 290.5000   700
       200   290.4300 | 290.5100   110
       400   290.4200 | 290.5200   100
       200   290.4100 | 290.5300   300
```

Volume and VWAP cover executions on NASDAQ only, not the consolidated tape.

## Design

| Module | What it does |
|---|---|
| `Wire` | Big-endian field accessors built on the compiler's `%caml_bytes_get*` and `%bswap*` primitives, so reading an integer never boxes an `int32`/`int64`. |
| `Message` | A typed variant for each message type that affects the book (`S R H A F E C X D U P Q B`); everything else is kept as raw bytes in `Other`. Lengths are checked against the spec. |
| `Feed` | Streams the length-prefixed file through a reusable 1 MiB buffer. Messages may straddle reads. Reads `.gz` directly from the CLI. |
| `Book` | Tracks each visible order by reference and keeps aggregate shares per price level. Also records trades, volume, VWAP and last price per symbol. Allocation-free once warm. |
| `Order_table` | Open-addressed hash table from order reference to order, stored as parallel `int array`s. Fibonacci hashing, linear probing, backward-shift deletion (no tombstones). |
| `Price_levels` | One side of one book as sorted parallel `int array`s, best level last. |
| `Reference_book` | The obvious version (`Hashtbl` + `Map`), kept as a test oracle and benchmark baseline. |
| `Writer` | Encodes `Message.t` back to the wire format, for round-trip tests and synthetic feeds. |
| `Synthetic` | A deterministic random session, so you can run everything without downloading NASDAQ data. |

There are two decode paths:

- **`Message.of_bytes`** builds a `Message.t`. It is convenient, and allocates about 19 words per Add Order.
- **`Book.apply_raw`** reads fields straight out of the buffer and updates the book
  without allocating.

A test replays a feed through both paths and asserts that the resulting books are identical.

### How the book avoids allocation
- **Orders:** `Order_table` keeps keys, `locate`/side (packed into one int), price
  and shares in four parallel `int array`s. Lookups return a slot index instead of a
  record, so nothing is boxed. Order references are close to sequential, so the hash
  is a multiply by an odd 63-bit constant followed by a shift. Deletion shifts later
  entries in the cluster back, so there are no tombstones and probes stay short.
- **Price levels:** each side is a sorted array with the best price at the end. Asks
  are stored under the negated price, so the same code handles both sides. Most
  activity is near the top of the book, which is the end of the array, so inserts
  and removes move only a few elements. Any price works, including sub-penny prices.
- **No closures on the hot path:** probing and binary search are top-level recursive
  functions, not local ones that capture variables.
- **Growth** is the only allocation, and it is amortized. `Book.reset` clears
  everything but keeps the storage, which the benchmark uses to measure the warm state.

### ITCH semantics worth knowing
- A **replace (`U`)** cancels the old order and adds a new one with a new reference on the same side, so the order loses time priority.
- **`C` executions** can print at a price different from the order's display price. Non-printable ones are left out of volume so they aren't counted twice with the cross.
- **`P` trades** are executions against hidden orders. They count toward volume but never touched the visible book.
- Order references are unique across the whole day, not just within a symbol.

## Testing

`dune runtest` runs:
- **Expect tests** that print the book ladder after each step of a scripted
  sequence (add, execute, cancel, replace, delete, execute-at-price), with VWAP checked by hand.
- A **hand-assembled Add Order** decoded from hex bytes taken from the spec layout.
- A **Quickcheck round trip**: `decode (encode m) = m` over 20,000 random messages of every type.
- A **framing test** that feeds the stream in random 1–37 byte reads through a 64-byte buffer, so messages straddle every boundary.
- `Book.invariant`, which checks that every price level equals the sum of its open orders, on a 50k-event synthetic feed.
- **Differential tests:** `Book` and `Reference_book` must agree on every symbol's full
  depth, stats and open orders across 5 random seeds. The `Book` starts with a 16-slot
  order table, so growth is exercised too. A symbol-filtered run and a reset-and-replay
  are checked the same way.
- A **model-based Quickcheck** of `Order_table` against `Hashtbl`: 200 runs of 3,000
  random add/remove/update operations on clustered keys, checking `Order_table.invariant`
  (every entry reachable from its home slot) after each operation.

## Real data

Tested on NASDAQ's full-day sample file for Dec 30, 2019 (`12302019.NASDAQ_ITCH50.gz`:
3.52 GB compressed, 8.25 GB raw, 268,744,780 messages, 8,906 symbols). Apple M3,
`--profile release`, OCaml 5.3, reading the uncompressed file:

| | Time | Throughput | Peak memory |
|---|---|---|---|
| `itch stats -decode` (every message decoded and length-checked) | 10.4 s | 26.0M msg/s | |
| `itch book -reference` (all symbols) | 147.7 s | 1.8M msg/s | 701 MB |
| `itch book` (all symbols) | 56.5 s | 4.8M msg/s | 253 MB |
| `itch book -at 12:00:00` (4 symbols) | 3.2 s | 42M msg/s | |

- Every message has the length the spec gives for its type, and the bytes consumed
  equal the file size exactly.
- The book never hits an unknown order reference, a negative level or an execution
  larger than the order. At the end of the day every order has been removed, as it
  should be after the close.
- `Book` and `Reference_book` print identical output for the full day and for the
  noon snapshot.

The real feed is slower per message than the synthetic one (4.8M vs ~8M msg/s). It has
8,906 symbols instead of 5, so the working set is much larger. It has not been profiled
yet; see the roadmap.

## Performance (synthetic)

```
$ dune exec bench/bench.exe -- -quota 3 -ascii
  Name                                Time/Run       mWd/Run   mjWd/Run
  Message.of_bytes Add_order           21.18ns        19.00w
  raw field reads Add_order             5.26ns
  frame scan 10k msgs              46_320.90ns         7.00w
  Reference_book 10k msgs       1_121_673.71ns   456_957.00w    87.05kw
  Book 10k msgs (warm, reset)     452_877.68ns        14.81w
```

`Book` takes about 45 ns per message, against 112 ns for the reference. It allocates
14.8 words per 10k-message run, all of it fixed cost rather than per message: the
callback closure (the same 7 words as the bare frame scan) plus the five symbol
strings from Stock Directory messages. The reference allocates about 46 words per
message and promotes about 2 words per message to the major heap.

End to end on a 5M-message synthetic file (149 MB, in the page cache), with ~480k
orders open at the end:

| | Throughput |
|---|---|
| Frame scan + count by type | ~127M msg/s |
| Full `Message.t` decode | ~35M msg/s |
| `itch book -reference` | ~3.8M msg/s |
| `itch book` | ~7.5–8.7M msg/s |

Both commands print identical output on that file.

## Usage

```bash
opam install dune core core_unix core_bench ppx_jane
dune build --profile release
dune runtest

# synthetic data
dune exec itch -- gen synth.itch -n 5000000
dune exec itch -- stats synth.itch
dune exec itch -- book synth.itch -top 3 -depth 5
dune exec itch -- book synth.itch -top 3 -depth 5 -reference   # the simple book, for comparison
dune exec itch -- dump synth.itch -type AEU -limit 10

# real data: NASDAQ publishes full-day sample files at
# https://emi.nasdaq.com/ITCH/Nasdaq%20ITCH/  (several GB each, gzipped)
curl -O "https://emi.nasdaq.com/ITCH/Nasdaq%20ITCH/12302019.NASDAQ_ITCH50.gz"
dune exec itch -- stats 12302019.NASDAQ_ITCH50.gz        # reads .gz directly
gunzip -k 12302019.NASDAQ_ITCH50.gz                      # faster: gzip is the bottleneck
dune exec itch -- book 12302019.NASDAQ_ITCH50 -at 12:00:00 -symbol AAPL -symbol SPY
```

## Roadmap
- [x] Allocation-free book: an open-addressed struct-of-arrays order table and sorted
      level arrays. 0 words per message once warm.
- [ ] Find out where the remaining time goes: on the real feed the book runs
      at 4.8M msg/s against 26M msg/s for decoding alone, so most of the cost is in the
      order table and level arrays, probably cache misses.
      Try packing an entry's fields into adjacent words (array-of-structs in one
      `int array`).
- [x] Snapshots: replay to a given time with `book -at HH:MM:SS`.
- [ ] Order-level (L3) queues per price, with queue position for a given order.
- [ ] Analytics on top: spread and depth over time, order-flow imbalance, trade-sign classification.
- [ ] `magic-trace` profile of the rebuild loop.
