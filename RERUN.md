# Rerun with the neighbour-scheduling fix: 12 containers, 3× runs

**Completed 18 December 2026.** All 6,000 runs from model commit `8b4f069`
passed the output checks. See [the December results](RESULTS.md) for the
estimates. The design below describes the launch plan. In the saved data,
agent preferences varied across repeats with the same `seed1` and
`privacyVal`. The analysis keeps these runs together in permutations and
interval estimates. The planned split between population and path variance
cannot be estimated from this run.

## Why

Every existing run (`~/ResearchCode/antitrust2-data`, Oct 2026) used code with
the neighbour-scheduling bug fixed in commit `49ab596` on branch
`fix-neighbor-scheduling`. In `takeAction`, `&` bound tighter than `>`. As a
result, actions spread to neighbours only on odd ticks and went at most one
step. Each agent could also receive a given action from a neighbour only once
per run. All four experiments must be rerun.

A 5-seed paired pilot (17 Dec 2026) found the following with the fix:

- VPN and deletion keep their sign.
- Sharing becomes path-dependent. Run-level effects range from −49 to +11
  Google-share points.
- At privacyVal 0.5, the spread across runs grows sharply. The SD rose from 2–3
  points to about 12 (baseline), 20 (VPN) and 31 (sharing). At 1.0 it barely
  changed.

Three times as many runs per experiment tightens every comparison. That
includes the baseline, which every effect is measured against.

## Design

| | Previous run | This run |
|---|---|---|
| Containers | 4 (one per experiment) | 12 (three shards per experiment) |
| Runs per container | 500 | 500 (unchanged) |
| Runs per experiment | 500 (250 per privacy level) | 1,500 (750 per privacy level) |
| Runs in total | 2,000 | 6,000 |
| Data | 3.7 GB per experiment, 15 GB in total | about 11 GB per experiment, 45 GB in total |
| Nodes | 4 | 12 (64-core, exclusive) |

Each container is one *(experiment, shard)* pair. It runs the existing
`container/run_experiment.sh` unchanged, with its own data and code
directories. The experiment is `index % 4` and the shard is `index / 4 + 1`:

| Slurm array index | Shard 1 | Slurm array index | Shard 2 | Slurm array index | Shard 3 |
|---|---|---|---|---|---|
| 0 | `baseline-1` | 4 | `baseline-2` | 8 | `baseline-3` |
| 1 | `vpn-1` | 5 | `vpn-2` | 9 | `vpn-3` |
| 2 | `deletion-1` | 6 | `deletion-2` | 10 | `deletion-3` |
| 3 | `sharing-1` | 7 | `sharing-2` | 11 | `sharing-3` |

Each shard writes to `$DATA_ROOT/<experiment>-<shard>` and has its own code copy
in `$CODE_ROOT/<experiment>-<shard>`.

No model or container code changes:

- **Shards are independent replications.** Each container runs `dataGen2.jl`
  for itself and draws its own seeds. Each shard has 50 populations × 5 reps ×
  privacy levels 0.5 and 1.0, so each experiment has 150 populations. This
  differs from the previous design of 5 × 50; see "Populations and reps"
  below.
- **Run keys stay unique across shards.** Each key starts with the
  millisecond timestamp of its own `dataGen2.jl` call. The analysis checks
  this in step 4.
- **Wall time per container should match the previous cluster run** (500
  runs on 63 workers). The pilot showed the same time per run with and without
  the fix.

## 1. Code changes before launch (done)

- **`container/slurm/run_experiment.slurm`**
  - The array is `0-11`.
  - `experiment="${experiments[$((SLURM_ARRAY_TASK_ID % 4))]}"` and
    `shard=$((SLURM_ARRAY_TASK_ID / 4 + 1))`.
  - Data and code go to `$DATA_ROOT/$experiment-$shard` and
    `$CODE_ROOT/$experiment-$shard`.
  - The roots are new `-v2` directories.
  - Each task gets its own code directory, so the 12 Julia compile caches
    never collide (see "Apptainer" in `RUNNING.md`).
- **`dataAnalysisPVal.R`**
  - `dataRoot` is `~/ResearchCode/antitrust2-data-v2`.
  - It loads `baseline-1 … sharing-3` with
    `paste0(rep(<experiments>, each = 3), "-", 1:3)`.
  - It stops if a run key appears twice.
  - `loadExperiments` assigns each run's experiment from the intervention
    ticks in `ctrl.csv`, not from the directory name, so nothing else
    changes.
- **`README.md`, `RUNNING.md`**: the Slurm and analysis sections describe
  the 12-task array.

## 2. Build the image (on the build machine)

The image holds only Julia 1.10 and the package dependencies. The model code is
rsynced from the checkout at run time. So the fix depends on **which commit is
checked out on the cluster**, not on the image.

```sh
apptainer build antiTrust.sif container/antiTrust.def   # or: singularity build ...
```

Copy `antiTrust.sif` to `$REPO_DIR/container/antiTrust.sif` on the cluster. All
12 tasks share this one image.

## 3. Launch (on the cluster)

```sh
cd $REPO_DIR
git fetch && git checkout fix-neighbor-scheduling   # or main, once merged
git log --oneline -1          # must contain commit 49ab596
grep -n '&& tick > cutOffTick' modelFunctions.jl   # must match
grep -n 'array=0-11' container/slurm/run_experiment.slurm   # must match

# Optional smoke test of the fix inside the image (a few seconds):
apptainer exec --bind "$PWD:/model" container/antiTrust.sif \
    julia /model/test/neighbor_scheduling.jl

mkdir -p /scratch/jschule4/antitrust2-data-v2
git rev-parse HEAD > /scratch/jschule4/antitrust2-data-v2/MODEL_COMMIT
sbatch container/slurm/run_experiment.slurm      # all 12 tasks
# sbatch --array=3,7,11 container/slurm/run_experiment.slurm   # e.g. sharing only
```

If the partition limits how many nodes one user can hold at once, Slurm queues
the remaining tasks. To cap it yourself, use `--array=0-11%6` (at most 6
running at a time).

**Do not reuse** the old data directories or the old `CODE_ROOT`. If an old
data directory already holds a control file, `run_experiment.sh` resumes from
it. With every row marked complete, it would then finish at once without
running the fixed code.

A failed or interrupted task can be resubmitted with the same `--array=<index>`.
It resumes from its control file.

## 4. Collect and analyse

Copy the 12 directories into `~/ResearchCode/antitrust2-data-v2/`:

```
antitrust2-data-v2/
  MODEL_COMMIT
  baseline-1/  baseline-2/  baseline-3/
  vpn-1/       vpn-2/       vpn-3/
  deletion-1/  deletion-2/  deletion-3/
  sharing-1/   sharing-2/   sharing-3/
    (each with data/ and state/)
```

Check before analysing:

```sh
cd ~/ResearchCode/antitrust2-data-v2
for d in */; do printf "%s %s\n" "$d" "$(ls $d/data | grep -c '^output')"; done   # expect 500 each
```

Before running, point `imageDir` in `dataAnalysisPVal.R` at a new folder if
the current figures in `~/ResearchCode/antiTrustImages` should be kept. Then
run `Rscript dataAnalysisPVal.R`. Keep the old `antitrust2-data` for the
old-vs-fixed comparison and for the referee reply.

For sharing at privacyVal 0.5, also report the distribution of run-level
effects, or the share of runs that tip. A few runs tip the whole network, so the
mean alone describes those results poorly.

## Populations and reps (decided: 50 × 5)

`dataGen2.jl` now uses `sweeps=50, reps=5`. Each shard has 50 populations
(agents and network, set by `seed1`), each run 5 times per privacy level
(`seed2`). The previous design was 5 populations × 50 reps.

- **Why:** runs that share a population can be correlated. Using more
  initial seeds with fewer repeats limits the impact of that dependence.
- **In the old runs, the population did not matter.** The between-population
  share of variance was 0.00–0.01 in every cell. The fixed model's imitation
  may change that, and this design is robust either way.
- **Seeds are drawn without replacement** from 1 to 10⁹. No two populations
  in a shard share a `seed1`, and no two runs share a `seed2`. With the old
  1 to 10,000 range and replacement, 50 `seed1` draws would collide about 12%
  of the time.
- **Paper** — describe 50 initial seed groups × 5 runs per privacy level
  per shard, with 3 shards per experiment (150 seed groups and 1,500 runs
  per experiment). Report the preference check alongside the design.
