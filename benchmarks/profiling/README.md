# Full-scene profiler

This headless harness keeps a resting 5×5×5 pile of one-metre, five-kilogram
boxes awake and steps the complete simulation synchronously. It is the canonical
scene benchmark for solver throughput, GC pressure, contact-set size, and
long-running stack stability.

It uses the live source in `../../src`. Generated bundles and profiles are
ignored.

## Build and run

Use Elm's standard optimizer:

```sh
cd benchmarks/profiling
elm make src/ProfileRestingBoxes.elm --optimize --output=profile.js
node runner.js profile.js 200
node runner.js profile.js 2000
```

The reported stability and contact metrics cover the last `min(300, steps)`
frames. A 200-step request therefore runs exactly 200 steps. For timing a
change, compare both short and long runs and use the steady-state differential:

```text
steady ms/step = (long milliseconds - short milliseconds)
                 / (long steps - short steps)
```

Always compare behavior metrics and the checksum as well as elapsed time.

## CPU and garbage collection

```sh
mkdir -p out
node --cpu-prof --cpu-prof-dir=out --cpu-prof-name=boxes.cpuprofile \
  --cpu-prof-interval=200 runner.js profile.js 2000
node analyze-cpu.js out/boxes.cpuprofile profile.js 30

node --trace-gc runner.js profile.js 2000
```

The CPU analyzer resolves anonymous optimized Elm functions and reports two
different views:

- **Inclusive on-stack time** charges a sample once to every compiled-bundle
  function name on its stack. It includes helper calls and is the correct view
  for comparing phases such as normal and friction solving. Node loader frames
  and Elm platform dispatch frames are omitted; rows overlap and therefore do
  not add up to 100%.
- **Leaf self hotspots** show where V8's samples landed. They are useful for
  finding expensive function bodies, but exclude time in callees. Every row
  repeats its inclusive value to prevent self time from being mistaken for a
  phase total.

Selected runtime and solver helpers are also attributed to their nearest Elm
caller. V8 reports garbage collection as a synthetic frame with no allocating
JavaScript caller, so CPU profiles cannot attribute GC to a solver phase. Use
the heap profile and `--trace-gc` for allocation analysis.

## Allocation profile

```sh
node --heap-prof --heap-prof-dir=out --heap-prof-name=boxes.heapprofile \
  --heap-prof-interval=8192 runner.js profile.js 2000
node analyze-heap.js out/boxes.heapprofile profile.js 30
```

Sampling allocations are noisy. Prefer repeated runs and use `--trace-gc` for
conclusions about total GC frequency and pause time. Like the CPU report, the
heap analyzer prints inclusive ownership first and leaf allocation sites
second. Inclusive rows overlap; they answer which higher-level phase caused an
allocation even when the actual object was created by a transform or runtime
constructor helper. One-time Elm bundle/setup allocation is excluded from the
ranking; only samples whose stack contains `ProfileRestingBoxes.run` count as
simulation allocation.

## Paired A/B

Compile the same harness against two worktrees or commits, then run both bundles
in one Node process:

```sh
node --expose-gc ab.js before.js after.js 2000 20
```

The script checks checksums first and alternates execution order to reduce
thermal and frequency bias.
