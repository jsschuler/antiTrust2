# Rerun with the neighbour-scheduling fix: 8 containers, 2× runs

**Status:** the step 1 edits are made (branch `fix-neighbor-scheduling`). Steps 2 to 4 are still to do.

## Why

Every existing run (`~/ResearchCode/antitrust2-data`, Oct 2026) used code with
the neighbour-scheduling bug fixed in commit `49ab596` on branch
`fix-neighbor-scheduling`. In `takeAction`, `&` bound tighter than `>`. As a
result, actions spread to neighbours only on odd ticks and went at most one
step. Each agent could also receive a given action from a neighbour only once
per run. All four experiments must be rerun.

A 5-seed paired pilot (17 Dec 2026) found two things with the fix:

- VPN and deletion keep their sign.
- Sharing becomes path-dependent. Run-level effects range from −49 to +11
  Google-share points.

Twice as many runs per experiment gives the sharing estimates enough power.

## Design

| | Previous run | This run |
|---|---|---|
| Containers | 4 (one per experiment) | 8 (two shards per experiment) |
| Runs per container | 500 | 500 (unchanged) |
| Runs per experiment | 500 | 1,000 |
| Runs in total | 2,000 | 4,000 |
| Data | 3.7 GB per experiment, 15 GB in total | about 7.4 GB per experiment, 30 GB in total |

Each container is one *(experiment, shard)* pair. It runs the existing
`container/run_experiment.sh` unchanged, with its own data and code
directories:

| Slurm array index | Experiment | Shard | Data directory |
|---|---|---|---|
| 0 | baseline | 1 | `$DATA_ROOT/baseline-1` |
| 1 | vpn | 1 | `$DATA_ROOT/vpn-1` |
| 2 | deletion | 1 | `$DATA_ROOT/deletion-1` |
| 3 | sharing | 1 | `$DATA_ROOT/sharing-1` |
| 4 | baseline | 2 | `$DATA_ROOT/baseline-2` |
| 5 | vpn | 2 | `$DATA_ROOT/vpn-2` |
| 6 | deletion | 2 | `$DATA_ROOT/deletion-2` |
| 7 | sharing | 2 | `$DATA_ROOT/sharing-2` |

No model or container code changes:

- **Shards are independent replications.** Each container runs `dataGen2.jl`
  for itself and draws its own seeds. The design is the same as before:
  5 population seeds × 50 reps × privacy levels 0.5 and 1.0.
- **Run keys stay unique across shards.** Each key starts with the
  millisecond timestamp of its own `dataGen2.jl` call. The analysis checks
  this in step 4.
- **Wall time per container should match the previous cluster run** (500
  runs on 63 workers). The pilot showed the same time per run with and without
  the fix.

## 1. Code changes before launch (done)

### `container/slurm/run_experiment.slurm`

Change the array to 8 tasks and give each task a shard:

```diff
-## Array index -> experiment: 0=baseline 1=vpn 2=deletion 3=sharing
+## Array index -> experiment (index % 4) and shard (index / 4 + 1):
+##   0-3 = baseline vpn deletion sharing, shard 1; 4-7 = the same, shard 2
 ...
-#SBATCH --array=0-3
+#SBATCH --array=0-7
 ...
-DATA_ROOT=/scratch/jschule4/antitrust2-data
-CODE_ROOT=/scratch/jschule4/antitrust2-code
+DATA_ROOT=/scratch/jschule4/antitrust2-data-v2   # NEW directory: see "Do not reuse" below
+CODE_ROOT=/scratch/jschule4/antitrust2-code-v2
 ...
 experiments=(baseline vpn deletion sharing)
-experiment="${experiments[$SLURM_ARRAY_TASK_ID]}"
+experiment="${experiments[$((SLURM_ARRAY_TASK_ID % 4))]}"
+shard=$((SLURM_ARRAY_TASK_ID / 4 + 1))
 ...
 "$REPO_DIR"/container/run_experiment.sh \
     "$experiment" \
-    "$DATA_ROOT/$experiment" \
-    "$CODE_ROOT/$experiment" \
+    "$DATA_ROOT/$experiment-$shard" \
+    "$CODE_ROOT/$experiment-$shard" \
     "$REPO_DIR/container/antiTrust.sif"
```

Each task gets its own code directory, so the 8 Julia compile caches never
collide (see "Apptainer" in `RUNNING.md`).

### `dataAnalysisPVal.R`

Point the analysis at the new data root, load both shards, and fail if keys
repeat:

```diff
-dataRoot <- "~/ResearchCode/antitrust2-data"
+dataRoot <- "~/ResearchCode/antitrust2-data-v2"
 ...
-dat <- loadExperiments(dataRoot, c("baseline", "vpn", "deletion", "sharing"))
+dat <- loadExperiments(dataRoot, paste0(rep(c("baseline", "vpn", "deletion", "sharing"), each = 2), "-", 1:2))
+stopifnot(!anyDuplicated(dat$control$key))
```

`loadExperiments` assigns each run's experiment from the intervention ticks in
`ctrl.csv`, not from the directory name. Loading the shard directories needs
no other change.

### `README.md` and `RUNNING.md`

Update the Slurm sections to describe the 8-task array.

## 2. Build the image (on the build machine)

The image holds only Julia 1.10 and the package dependencies. The model code is
rsynced from the checkout at run time. So the fix depends on **which commit is
checked out on the cluster**, not on the image.

```sh
apptainer build antiTrust.sif container/antiTrust.def   # or: singularity build ...
```

Copy `antiTrust.sif` to `$REPO_DIR/container/antiTrust.sif` on the cluster.

## 3. Launch (on the cluster)

```sh
cd $REPO_DIR
git fetch && git checkout fix-neighbor-scheduling   # or main, once merged
git log --oneline -1          # must be 49ab596 or a later commit containing it
grep -n '&& tick > cutOffTick' modelFunctions.jl   # must match

# Optional smoke test of the fix inside the image (a few seconds):
apptainer exec --bind "$PWD:/model" container/antiTrust.sif \
    julia /model/test/neighbor_scheduling.jl

mkdir -p /scratch/jschule4/antitrust2-data-v2
git rev-parse HEAD > /scratch/jschule4/antitrust2-data-v2/MODEL_COMMIT
sbatch container/slurm/run_experiment.slurm      # all 8 tasks
# sbatch --array=3,7 container/slurm/run_experiment.slurm   # e.g. sharing only
```

**Do not reuse** the old data directories or the old `CODE_ROOT`. If an old
data directory already holds a control file, `run_experiment.sh` resumes from
it. With every row marked complete, it would then finish at once without
running the fixed code.

A failed or interrupted task can be resubmitted with the same `--array=<index>`.
It resumes from its control file.

## 4. Collect and analyse

Copy the 8 directories into `~/ResearchCode/antitrust2-data-v2/`:

```
antitrust2-data-v2/
  MODEL_COMMIT
  baseline-1/  baseline-2/  vpn-1/  vpn-2/  deletion-1/  deletion-2/  sharing-1/  sharing-2/
    (each with data/ and state/)
```

Check before analysing:

```sh
cd ~/ResearchCode/antitrust2-data-v2
for d in */; do printf "%s %s\n" "$d" "$(ls $d/data | grep -c '^output')"; done   # expect 500 each
```

Then run `Rscript dataAnalysisPVal.R`. Keep the old `antitrust2-data` for the
old-vs-fixed comparison and for the referee reply.

## Open questions

- **More sharing runs?** Sharing showed the most spread across runs. A third
  sharing shard (array index 8, `sharing-3`) would add 500 runs at the cost
  of one more node. It would need its own index mapping in the Slurm
  script.
- **Population seeds per shard.** Each shard draws only 5 population seeds,
  so each experiment has 10 in total. If between-population variation
  dominates the sharing results, raising `sweeps` in `dataGen2.jl` would
  help more than more reps.
