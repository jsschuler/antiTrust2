# Results log

## 2026-12-18 · Rerun after the neighbour-scheduling fix

VPN access raised average incumbent usage the most. Deletion raised it by
less than two percentage points in both populations. **Sharing lowered mean
usage while raising median usage in both populations.** A minority of sharing
runs ended up with very low incumbent usage, pulling down the mean.

### Incumbent usage over ticks 50–500

Usage is the percentage of agents on Hoogle at the end of a tick, averaged
over the 451 ticks in each run. Each row summarizes 750 runs. Changes are
percentage points relative to the corresponding entrant-only baseline.

| Privacy preferences | Scenario | Mean | Median | Change (95% CI) | Permutation p |
| --- | --- | ---: | ---: | ---: | ---: |
| More privacy-conscious (0.5) | Baseline | 73.56% | 70.64% | — | — |
| | VPN | 87.16% | 89.77% | +13.60 (+12.46 to +14.75) | <0.001 |
| | Deletion | 75.12% | 76.66% | +1.56 (+0.22 to +2.91) | 0.0333 |
| | Sharing | 65.53% | 74.42% | −8.03 (−10.44 to −5.63) | <0.001 |
| Uniform (1.0) | Baseline | 91.11% | 91.15% | — | — |
| | VPN | 97.67% | 98.40% | +6.55 (+6.11 to +6.99) | <0.001 |
| | Deletion | 92.89% | 93.68% | +1.77 (+1.20 to +2.34) | <0.001 |
| | Sharing | 88.71% | 97.13% | −2.41 (−3.91 to −0.90) | 0.00133 |

### Why sharing's mean and median differ

At `privacyVal = 0.5`, the middle 90% of runs spanned 7.8% to 99.5% incumbent
usage with sharing and 56.4% to 98.8% at baseline. With sharing, 222 of 750
runs (29.6%) averaged below 50% incumbent usage, compared with 2 of 750
(0.3%) at baseline. The counts by shard were 77, 75 and 70 with sharing
and 1, 0 and 1 at baseline. At `privacyVal = 1.0`, the corresponding totals
were 50 of 750 (6.7%) and 0 of 750. The 50% threshold describes an entrant
majority over the observation window. It says nothing about permanence.

The October sweeps also showed a negative mean effect of sharing, but at
1.0 the estimate has shrunk from about −26 to −2.4 points. At 0.5, the VPN
estimate has grown from about +5.7 to +13.6 points. Both the model and the
simulation draws changed between sweeps, so these differences cannot be
attributed solely to the scheduling fix.

### Agent preferences and time trends

Sharing moved agents at opposite ends of the privacy scale in different
directions. In the more privacy-conscious population, mean incumbent usage
at privacy indices up to 0.05 fell from 97.8% to 72.3%. At indices of 0.95
and above it rose from 32.8% to 49.4%. The six comparisons of full agent
curves all had unadjusted p ≤ 0.003.

At tick 500, median incumbent usage in the more privacy-conscious population
was 72% at baseline, 100% with VPN access, 79% with deletion and 80% with
sharing. With uniform preferences the corresponding medians were 92.5%,
100%, 95% and 99%. The six tests of the full median time curves all had
unadjusted p ≤ 0.002.

### Design and checks

The 12 shards in `antitrust2-data-v2` record model commit `8b4f069`. All
6,000 run keys were unique and each run contained all 100 agents at each of
500 ticks. The scenarios used separate seeds, so the contrasts are unpaired.

**The repeats did not hold agent preferences fixed.** For every combination
of `seed1` and privacy level (1,200 groups), all 100 agent IDs showed
variation in the saved privacy index across five runs. The data support
scenario comparisons but cannot separate variation in agent draws from
variation in the subsequent simulation path.

The permutation tests keep each five-run `seed1` group together within
each privacy level. The intervals use Welch's method on the 150 group means
per arm. Run tests use 1,500 permutations and curve tests use 1,000. Reported
p-values include the observed statistic and have no multiple-testing
adjustment. The November entry below records the earlier model's results.

## 2026-11-03: by-privacy-level analysis of the October sweeps

Data: the four October 2026 sweeps (`baseline`, `vpn`, `deletion`, `sharing`),
500 runs each, 250 at `privacyVal` 0.5 and 250 at 1.0. Numbers come from
`dataAnalysisPVal.R` (`effect_size_summary.csv`, 18 rows).

### Headline

Privacy remedies that let users stay on the incumbent strengthen it. Only data
sharing erodes its dominance, and it does so at the expense of the most
privacy-minded users.

Incumbent ("Hoogle") share of searches from tick 50 on:

| | Less privacy-minded (`privacyVal` 1.0) | More privacy-minded (`privacyVal` 0.5) |
| --- | --- | --- |
| Baseline (entrant only) | 80.7% | 61.4% |
| VPN | +0.6 points (p = 0.028) | +5.7 points (p < 0.002) |
| Deletion right | +0.8 points (p = 0.014) | +1.5 points (p = 0.002) |
| Sharing right | −26.0 points (p < 0.002) | −12.1 points (p < 0.002) |

Every intervention is also significant at the agent level and over time, at
both privacy levels (p ≤ 0.011).

### Findings

1. **VPN and deletion help the incumbent.** Both let privacy-minded users
   protect themselves without leaving it. With VPN, the most privacy-minded
   agents stay on the incumbent about 30% of the time, against about 12%
   without, and in more privacy-minded runs the median incumbent share settles
   around 68% against 61%, a gap that persists to tick 500. Deletion works the
   same way, more weakly.
2. **Sharing is the only remedy that cuts the incumbent's share.** Copying a
   user's history to the entrant removes the incumbent's personalization
   advantage. Privacy-indifferent agents end up splitting about 50/50 between
   the engines instead of staying about 93% on the incumbent.
3. **Sharing hurts the most privacy-minded users.** Once the entrant holds
   their history it personalizes for them too, so they lose their only
   unpersonalized option, and some drift back to the incumbent (about 48%
   against 30% at a privacy index of 0.9).
4. **Agents respond to their own preference, not the population.** At a given
   privacy index the agent-level curves are nearly identical across the two
   `privacyVal` levels. The population mix only sets how many agents sit at
   each point, which is what moves the aggregate result.

### The sharing result depends on the population

The paper's run (May 2025) used `privacyVal` 0.1, where about 83% of agents
have a privacy index above 0.85 (against 39% at 0.5 and 15% at 1.0). There,
sharing *raised* the incumbent's share, from 28.7% to 46.0%, because the
privacy-minded agents pushed back to the incumbent dominated. The new runs sit
further along the same curve, where the privacy-indifferent majority
dominates.

The model also changed between the two runs (commit `212634e`): sharing now
transfers a fixed snapshot rather than a live link to the incumbent's data, the
incumbent no longer records each search twice, and searches keep both bounds
across failed guesses. How much these contribute to the flip is untested.

### Caveats

- **Sharing adoption is essentially random.** Agents keep the sharing action
  about 49% of the time at every privacy level (43% at the very top), because
  at the moment of choosing both engines personalize identically. Agents can't
  foresee that sharing removes the unpersonalized alternative; this is a
  modelling choice the paper needs to state and defend.
- **Copied history persists by design.** Removing it is the deletion action's
  job, but each experiment enables a single intervention, so in the `sharing`
  experiment the copy is permanent. Sharing combined with deletion is untested.
- **VPN and deletion effects are small** in the less privacy-minded population
  (under 1 point); their substantive effect is in the more privacy-minded runs.

### Open checks

- Run `baseline` and `sharing` at `privacyVal` 0.1 on the current code, to
  confirm the population, not the code fixes, explains the flip.
- Decide whether the paper keeps the sharing scenario, and if so how it
  presents the adoption mechanism.

### Analysis changes behind these numbers

- All three analyses (run, agent, time) are run separately for each
  `privacyVal`. Pooling the two levels put the time-trend median between two
  clusters of runs and left those tests with almost no power.
- The agent-level moving window is ±0.025 on the privacy index (was ±0.0025),
  so curves span 0.025–0.975.
- Time-trend gaps are summed over ticks rather than Monte Carlo estimated.
