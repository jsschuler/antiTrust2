suppressPackageStartupMessages({
  script_arg <- grep("^--file=", commandArgs(), value = TRUE)
  repo_root <- dirname(dirname(normalizePath(sub("^--file=", "", script_arg))))
  source(file.path(repo_root, "analysisFunctions.R"))
})

# Two populations per arm, two runs each. Every permutation must leave the
# two runs together, even when rows from different populations interleave.
population <- rep(1:4, 2)
treated <- population > 2
share <- c(10, 20, 30, 40, 12, 22, 32, 42)
shuffle <- groupShuffle(treated, population)
set.seed(7)
for (i in 1:100){
  perm <- shuffle()
  stopifnot(identical(perm[1:4], perm[5:8]), sum(perm) == 4)
}
stopifnot(inherits(try(groupShuffle(c(TRUE, treated[-1]), population), silent = TRUE), "try-error"))
test <- runLevelTest(share, treated, 4, population)
stopifnot(test$obs == 20, all(test$null %in% c(-20, -10, 0, 10, 20)))

runs <- data.table(key_id = letters[1:8], seed1 = population, treated = treated,
                   googPct = share, privacyVal = .5,
                   experiment = ifelse(treated, "sharing", "baseline"))
setnames(runs, "key_id", "key")
summary <- runSummary(runs)
ci <- t.test(c(31, 41), c(11, 21))$conf.int
stopifnot(all(summary$n_runs == 4), all(summary$n_seed_groups == 2),
          summary[experiment == "sharing", effect_pp] == 20,
          summary[experiment == "sharing", ci95_low_pp] == ci[1],
          summary[experiment == "sharing", ci95_high_pp] == ci[2])
time <- timeTest(runs[, tick := 50L], 4, nPerm = 8)
stopifnot(identical(time$null, abs(test$null)))

agents <- runs[, .(key, agent = 1L, blissPoint = .5, unifExp = 1)]
agents[1, blissPoint := .4]
audit <- checkPreferences(agents, runs)
stopifnot(sum(audit$changed) == 1, audit[seed1 == 1, changed] == 1)

# Use a complete launch manifest with a false completion flag, as on disk.
root <- tempfile("shard-test-")
dir <- file.path(root, "baseline-1", "data")
dir.create(dir, recursive = TRUE)
manifest <- data.table(key_id = "a", agtCnt = 2, modRun = 50, privacyVal = .5,
                       duckTick = 30, vpnTick = -10, deletionTick = -10, sharingTick = -10,
                       complete = FALSE)
setnames(manifest, "key_id", "key")
fwrite(manifest, file.path(dir, "ctrl.csv"))
fwrite(data.table("a", 1:2, .2, 1, 2), file.path(dir, "agentsa.csv"), col.names = FALSE)
out <- data.table("a", rep(1:50, each = 2), rep(1:2, 50), c("google", "duckDuckGo"),
                  30, -10, -10, -10, FALSE)
writeOutput <- function(x) fwrite(x, file.path(dir, "outputa.csv"), col.names = FALSE)
writeOutput(out)
dat <- loadExperiments(root, "baseline-1")
stopifnot(dat$runPct$googPct == 50, nrow(dat$timePct) == 50)
for (bad in list(out[-1], rbind(out[-1], out[2]))){
  writeOutput(bad)
  stopifnot(inherits(try(loadExperiments(root, "baseline-1"), silent = TRUE), "try-error"))
}
unlink(root, recursive = TRUE)
cat("Passed population permutations, interval estimates and shard integrity checks.\n")
