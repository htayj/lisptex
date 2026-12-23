# x-pagehang: the page suite that ran into its time limit

LuaTeX loops, not lisptex. On a few split insertions the reference runs into a memory bug of its own and either never ends or gives wrong pages. The shrinker of the tests then needs longer than the 900 s the suite is allowed. `src/page` is unchanged.

The loop is reproduced, as are both ways the shrinker runs over the limit. The lead's exact batch is not: its log was cut to 80 lines and later overwritten. Which case failed in that run, and whether LuaTeX looped or gave a wrong page there, is therefore unknown.

## What happened

1. The lead's log (`$TMPDIR/lead/gate.txt`, since overwritten) showed that check-it had already printed a failing batch. So a property had failed and the time went into shrinking. All the cases left in the log had no `\output`, which points to `builder-decisions-agree-with-luatex`.
2. Of 5,600 random cases against LuaTeX, 3 failed: LuaTeX looped on one (killed after 60 s, twice), and gave other pages than lisptex on two. At that rate about one default suite run in eight (240 cases) fails.
3. All three agree with lisptex as soon as LuaTeX has more node memory at the start.

### The bug in LuaTeX

With `--ini`, LuaTeX starts with 500 words of node memory (`status.var_mem_max`) and moves the block with `realloc` when it grows. The likely place is this line of `fire_up` in `buildpage.c`:

    ins_ptr(p) = prune_page_top(broken_ptr(r), false);

`ins_ptr(p)` is a place in that block, and `prune_page_top` allocates glue. If the block moves during the call and the address was computed before it, the result is written to the old block. The insertion keeps its old list, which is by then in the insertion box too.

The line is inferred from the source, not seen in a debugger. The dependence on memory is measured: this case was run with 0 to 299 extra kern nodes allocated first, and LuaTeX looped with 63, 275 and 276 of them and agreed with lisptex with all other numbers.

    \vsize 50pt, \dimen100=10pt, \count100=1000, all glue parameters 0
    box 10pt
    \insert100{box 10pt, \penalty0, box 10pt, \penalty0, box 10pt}
    \penalty-10000, box 10pt, \penalty-10000, box 10pt, \penalty-10000

### Why the suite did not end

The shrinker of `batch-generator` (`tests/nodes/package.lisp`) runs whole batches again, up to 600 times.

- A failure that does not come back costs 71,280 runs of LuaTeX (counted), about an hour at 50 ms each.
- A failure that is a loop costs 60 s for each candidate that still loops, so 15 of them use up the 900 s.

## What changed (all in `tests/page`)

- **Reference:** `case-source` first allocates and frees 2,000 nodes of each kind a case needs, so the block does not move during a case. The four-item case above and the looping random case are pinned.
- **Deadline:** each case has 5 s in lisptex (`LISPTEX_PAGE_CASE_SECONDS`), LuaTeX has 60 s as before (`LISPTEX_PAGE_REFERENCE_SECONDS`).
- **No answer:** a case without an answer in time, or without a transcript, is logged and tried once more, since a busy host can cause that. The second time it is a failure.
- **Log:** failing cases go in full to `page-failures.log` in the temporary directory, with the functions on the stack after a timeout. The test output prints the path; under `nix develop` it is in a `nix-shell.*` directory below `TMPDIR`. The case being run is in `page-running-*.lisp`, which stays if the process is killed.
- **Shrinking:** starts from the one case that failed and stops after 120 s (`LISPTEX_PAGE_SHRINK_SECONDS`). A failure that does not come back costs one more run, and is reported with `:not-reproduced`.
- `vsplit-keeps-every-node` drew a random number while judging a case; it is part of the case now.

The watchdog has tests of its own: a judge that loops, a failure that does not come back, one that does, and a LuaTeX that loops.

## Is a looping LuaTeX killed?

Yes. Tried with a 5 s limit on a TeX macro that calls itself, on one that also writes to the log, and on `os.execute("sleep 98765")` under `--shell-escape`. Each ended after 5 s with status 137 and no process was left.

Two things are stricter now: `timeout` sends KILL instead of TERM, and LuaTeX may write at most 20 MB, as a loop that writes could otherwise fill the disk or our heap.

## Cases run

| Property | Cases | Failures |
|---|---|---|
| Against LuaTeX, no `\output`, before the change | 2,800 | 1 (loop) |
| Against LuaTeX, with `\output`, before the change | 2,800 | 2 (other pages) |
| Against LuaTeX, no `\output`, after | 9,500 | 0 |
| Against LuaTeX, with `\output`, after | 9,500 | 0 |
| `vert-break`, pages, conservation, `\vsplit`: each | 180,000 | 0 |
| `run-case` alone, looking for loops in lisptex | 180,000 | 0 |
| Cases left in the lead's log (one with a line filled in) | 4 | 0 |

At the old rate, about 10 failures would be expected in the 19,000 runs after the change. The slowest lisptex case seen took 29 ms.

With two bugs planted, the properties still failed as they should: a wrong insertion size after 4 s, shrunk to three items, and a random endless loop in `split-off-remainder` after 25 s.

## For the lead

- Other suites that compare insertions with `luatex --ini` can meet the same bug. `*reserve-node-memory*` in `tests/page/oracle.lisp` can be copied.
- Every other user of `batch-generator` still has the slow shrinker. `judged-batch` in `tests/page/properties.lisp` could move to `tests/nodes`, which is not mine to change.
- `scripts/test/run-all.sh` keeps only the last 80 lines of a failing suite, which is why the first failing case was lost.

## Test run

    TMPDIR=/home/taylor/.cache/lisptex-tmp flock -w 14400 /home/taylor/worktrees/.lisptex-slot.0 \
      agent-job -- nix develop -c make test JOBS=1 SYSTEMS="lisptex-page"

    PASS      lisptex-page               19s
