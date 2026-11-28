# Experimental Design and Statistical Method for a Replicated Simulation of the Land-Based Trauma System

## Abstract

<small>[Return to Top](#contents)</small>

This document is the design record for the replicated experiments reported in the companion paper on the land-based trauma system [[1]](#references). For each experiment it states the configuration, the campaign horizon, the replication count, the control seed, the parameters overridden against the shipped default and the command that invokes it, and a protocol matrix sets every experiment beside the others. For the replication framework beneath them it states how independence between replications is established, which interval method each kind of response uses and why, how the comparisons of one experiment are adjusted for their number, what pairing arms on a control seed does and does not buy, how a pool's queue and occupancy are measured, how many replications a given resolution requires and why no warm-up period is discarded. Replications are independent by construction rather than by measurement, each being a pure function of a distinct seed, and every property the framework rests on is asserted by a regression check that runs whenever the model changes. Antithetic pairing was trialled as a variance reduction scheme and withdrawn, and the pairing of arms on a control seed is measured to leave their responses uncorrelated. No finding about the performance of the trauma system appears here; the one experiment reported in full, the force regeneration comparison, measures the mechanism generating casualty arrivals rather than the system treating them. A reader can reproduce any result the companion paper states, audit the measurement behind it, or cost the further runs an unresolved one would need.

## Contents

<small>[Return to Top](#contents)</small>

<!-- TOC START -->
- [Abstract](#abstract)
- [Contents](#contents)
- [Introduction](#introduction)
- [The Replication Framework](#the-replication-framework)
  - [Independence of Replications](#independence-of-replications)
  - [The Withdrawn Antithetic Pairing](#the-withdrawn-antithetic-pairing)
  - [Interval Methods](#interval-methods)
  - [Pairing Arms on a Control Seed](#pairing-arms-on-a-control-seed)
  - [Queue and Occupancy Measurement](#queue-and-occupancy-measurement)
  - [Replication Count and Resolution](#replication-count-and-resolution)
  - [Warm-up Classification](#warm-up-classification)
- [The Sustained-Operations Horizon](#the-sustained-operations-horizon)
  - [The Protocol](#the-protocol)
  - [Classifying Stability](#classifying-stability)
  - [The Welch Diagnostic at Length](#the-welch-diagnostic-at-length)
  - [The Checks That Defend These Properties](#the-checks-that-defend-these-properties)
  - [A Replication Lost to Its Host](#a-replication-lost-to-its-host)
- [Which Published Figures Rest on a Tracked Evidence Set](#which-published-figures-rest-on-a-tracked-evidence-set)
  - [The Rule](#the-rule)
  - [The Audit](#the-audit)
  - [Why the Checks Do Not Share a Table Parser](#why-the-checks-do-not-share-a-table-parser)
- [Experimental Designs](#experimental-designs)
  - [Protocol Matrix](#protocol-matrix)
  - [Comparative Scenario Analysis](#comparative-scenario-analysis)
  - [Campaign Time Series of Queue Length and Degraded Care](#campaign-time-series-of-queue-length-and-degraded-care)
  - [The R2B Pre-Open Hold Window](#the-r2b-pre-open-hold-window)
  - [The Post-Operative Intensive Care Gate](#the-post-operative-intensive-care-gate)
  - [Forward Holding Decision Frontier](#forward-holding-decision-frontier)
  - [R2B Holding Capacity vs. Evacuation Threshold Sweep](#r2b-holding-capacity-vs-evacuation-threshold-sweep)
  - [Transport Fleet-Size Sweep](#transport-fleet-size-sweep)
  - [National Support Base Demand and the Airlift Schedule](#national-support-base-demand-and-the-airlift-schedule)
  - [Strategic Airlift Reliability Sweep](#strategic-airlift-reliability-sweep)
  - [Role 4 Bed Demand](#role-4-bed-demand)
  - [Evacuation Policy Sweep](#evacuation-policy-sweep)
  - [R2E Holding Establishment Sweep](#r2e-holding-establishment-sweep)
  - [High-Intensity Policy by Establishment Grid](#high-intensity-policy-by-establishment-grid)
  - [Moderate-Intensity Policy by Establishment Grid](#moderate-intensity-policy-by-establishment-grid)
  - [High-Intensity Sortie Interval by Policy and Establishment Grid](#high-intensity-sortie-interval-by-policy-and-establishment-grid)
  - [High-Intensity Replications of the Lever Experiments](#high-intensity-replications-of-the-lever-experiments)
  - [Forward Surgical Saturation Release Sweep](#forward-surgical-saturation-release-sweep)
  - [Surgical Team Establishment Sweep](#surgical-team-establishment-sweep)
  - [R2E Intensive Care Bed Establishment Sweep](#r2e-intensive-care-bed-establishment-sweep)
  - [R2E Operating Theatre Establishment Sweep](#r2e-operating-theatre-establishment-sweep)
  - [Surgery and Post-Operative Bed Sweep](#surgery-and-post-operative-bed-sweep)
  - [R2B Second Theatre Sweep](#r2b-second-theatre-sweep)
  - [Surgical Package Sweep](#surgical-package-sweep)
  - [Critical-Care Places per Sortie Sweep](#critical-care-places-per-sortie-sweep)
  - [Priority 1 Triage Share Sweep](#priority-1-triage-share-sweep)
  - [Post-Definitive Intensive Care Share Sweep](#post-definitive-intensive-care-share-sweep)
  - [Forward Evacuation Delay Sweep](#forward-evacuation-delay-sweep)
  - [Damage Control Rate Sweep](#damage-control-rate-sweep)
  - [High-Intensity Mortality Under Okinawa's Flow and Capacity](#high-intensity-mortality-under-okinawas-flow-and-capacity)
  - [Adequacy Verdict Criteria](#adequacy-verdict-criteria)
  - [Casualty Surge Event Stress Test](#casualty-surge-event-stress-test)
    - [Event Size Sweep](#event-size-sweep)
  - [Treated-Cohort Mortality at the Sustained Horizon](#treated-cohort-mortality-at-the-sustained-horizon)
  - [Died-of-Wounds Calibration](#died-of-wounds-calibration)
  - [Sensitivity Screens](#sensitivity-screens)
  - [The Results Document and the Seed-42 Verification](#the-results-document-and-the-seed-42-verification)
- [Force Regeneration Under Reinforcement](#force-regeneration-under-reinforcement)
- [Provenance](#provenance)
  - [The Cost of Reproducing the Evidence](#the-cost-of-reproducing-the-evidence)
- [Limitations of the Designs Recorded Here](#limitations-of-the-designs-recorded-here)
- [Conclusion](#conclusion)
- [References](#references)
<!-- TOC END -->

---

## Introduction

<small>[Return to Top](#contents)</small>

This project reports its work across several documents. A results paper reports every measurement the replicated experiments produced, without interpretation, and verifies one seed-42 campaign against its configured rates [[2]](#references). A system reference describes how the simulation is built, what each trajectory does and which assumptions it rests on [[3]](#references). A second paper reports the replicated experiments and the planning options that follow from them [[1]](#references). This document serves that second paper, the companion paper: it holds the experimental designs and the statistical method that paper states the conclusions of.

The division is one of audience rather than of subject. A planner reading the companion paper needs to know that three ambulances are sufficient and that the evidence for it is a queue that collapses between one and two vehicles. A reader auditing that recommendation needs to know that it rests on thirty replications per fleet size at one control seed, at both the shipped and `high_intensity` casualty rates, and which script produces it. The first reader is served by omitting that detail and the second by recording it, so it is recorded here.

Every measured result about the performance of the trauma system belongs to the companion paper, and the one experiment reported here in full is the exception the abstract names. Where a design below depends on a measured property of the model, such as the stream divergence between two arms, it states the property and cites the section of the companion paper that reports the measurement.

The document is presented in five parts. The first describes the replication framework every experiment runs through, the interval methods used and the way queue and occupancy are measured. The second defines the sustained-operations horizon and the way a response's stability is classified. The third records which published figures rest on a tracked evidence set. The fourth sets out the protocol matrix and the design of each experiment in turn, including the sensitivity screens and why they were set aside. The fifth reports the force regeneration experiment and records the provenance of the figures and the limitations the designs carry.

---

## The Replication Framework

<small>[Return to Top](#contents)</small>

Every experiment runs through the project's multi-run replication framework (`run_replications()`, `R/replication.R`), which executes a requested number of independent replications of the model and returns their monitoring data with a replication index attached. The model itself is built on the `simmer` discrete event simulation package for R [[4]](#references).

The unit of analysis is the replication throughout. Every response is reduced to one number per replication, such as the mean queue at a resource over the closing window or the count of casualties taking a given pathway, before any statistic is taken across replications. Observations within one campaign are not independent of one another, so no interval in this project is ever taken across casualties or across days.

### Independence of Replications

Independence follows from how a replication is built rather than being inferred from the output. Two facts establish it.

First, `run_once()` (`R/replication.R`) is a pure function of its seed: re-running a seed reproduces its output exactly, whether or not another run happens in between and in whichever process it runs, so the seed is all that distinguishes two replications and no other channel connects them. Second, `run_replications()` draws a distinct seed for each replication, taking them in one call from the caller's control seed before any replication begins. Independent seeds into a pure function give independent replications, which is a deterministic argument rather than one a finite sample of correlations could support.

Running replications in parallel preserves both facts. They are dispatched through `mclapply()` under `RNGkind("L'Ecuyer-CMRG")` with `mc.set.seed = TRUE`, which gives each worker its own stream of the MRG32k3a generator [[5]](#references), the streams lying $2^{127}$ steps apart [[6]](#references). The replications do not rely on that spacing, because `run_once()` reseeds the generator with the replication's own seed and so replaces the worker's stream. Each replication starts from a point of the generator's period of about $2^{191}$ fixed by its seed alone, so overlap between two replications within a campaign is negligibly likely, though not excluded by construction as it would be for streams derived with `nextRNGStream()`. Both dispatch paths, the parallel one and the serial fallback used at a single replication and on platforms without forking, run under the one generator, so a replication's output depends on its seed and not on the path or the core count that produced it.

The framework also captures the caller's generator kind and stream position on entry and restores both on exit. Without that, the first measurement taken in a session would draw its seeds under a different generator from the second, and a measurement would depend on what preceded it rather than on its control seed alone.

### The Withdrawn Antithetic Pairing

No variance reduction scheme sits on top of that framework. Antithetic pairing, in which each replication is paired with a second run driven by the complements of its uniform random numbers so that the two errors partly cancel [[7]](#references), was used earlier in the project and then withdrawn, because neither of the conditions it needs holds for this model.

Its reach stops at the arrival generators, since `simmer` draws service times and routing probabilities from the global stream inside its own event loop, in an order set by event timing rather than by entity. The technique also requires the response to move consistently in one direction with the input uniforms, and casualty arrivals do not, their rate being scaled by an effective force size that trajectory outcomes themselves add to and subtract from. Measurement agrees: over 75 pairs the within-pair correlation on total casualties is $-0.04$ (95% confidence interval $[-0.27, +0.19]$), worth a variance reduction of about 3% and indistinguishable from none.

### Interval Methods

Four methods are used, each on the kind of response it suits, and each is named wherever a figure it produces is reported. The unit of analysis is the replication under the first three; the bootstrap, described last, is the exception. A further rule, Holm's adjustment, governs which paired differences are read as resolved.

**Student $t$ interval on the mean across replications.** This is the default and covers every mean, count and rate that is reduced to one number per replication [[8]](#references),

$$\bar{x} \pm t_{0.975,\;n-1}\,\frac{s}{\sqrt{n}}$$

where $n$ is the replication count, $\bar{x}$ the mean across replications of the per-replication response and $s$ its sample standard deviation. The same expression is evaluated in `summarise_replications()` (`R/replication.R`), in the comparative scenario runner (`R/scenario_runner.R`) and everywhere in the analysis pipeline that reports an interval, so an interval quoted in the results paper, one shown in the Shiny console and one written to a CSV output are the same quantity computed the same way. Where a comparison sets two configurations run at the same control seed against each other, the interval is on the mean of the per-replication paired difference rather than on the difference of the two means, and the paired difference is accompanied by a $p$-value from the paired $t$ test. What the pairing does and does not buy is measured under [Pairing Arms on a Control Seed](#pairing-arms-on-a-control-seed).

**Holm's step-down adjustment across the comparisons of one experiment.** An experiment reports many paired differences at once, every response of every arm against the reference arm, and judged one at a time about one null difference in twenty would exclude zero by chance. Each tracked paired-difference file is therefore one family, holding every comparison of one experiment at one casualty intensity, and its $p$-values are adjusted by Holm's step-down procedure at a family-wise level of 5% [[9]](#references). The $m$ $p$-values of a family are ordered $p_{(1)} \le \dots \le p_{(m)}$, and $p_{(i)}$ is rejected while $p_{(j)} \le 0.05/(m - j + 1)$ for every $j \le i$; the first failure and every value above it are retained. The procedure controls the family-wise error rate whatever the dependence between the responses, which matters because queue, occupancy and deaths move together, and it rejects everything the Bonferroni correction rejects and possibly more. `holm_adjust()` (`R/analysis_common.R`) writes the adjusted value to each file's `p_holm` column beside the unchanged 95% interval, and a difference is reported as resolved only where its interval excludes zero and its adjusted $p$-value is at most 0.05.

**Exact binomial (Clopper-Pearson) interval on a proportion.** This applies to one response, the share of campaigns that collapse in the airlift reliability sweep, where each campaign is one trial and a per-replication rate would describe no replication. An exact interval is used because a count of zero is then reported with an interval above zero rather than as an exactly known rate. Every other rate, the died-of-wounds rates included, is reduced to one value per replication and takes the Student $t$ interval above, casualties within one campaign not being independent trials.

**Normal approximation for sizing, never for reporting.** The replication count a given resolution requires is $n = (z_{0.975}\,s/h)^2$ for a target half-width $h$ and a measured standard deviation $s$ (see [Replication Count and Resolution](#replication-count-and-resolution)). It sizes an experiment and appears in the `reps_needed` columns of the tracked paired differences; no reported interval is computed from it.

**Bootstrap for variance-based sensitivity indices.** The confidence interval on a Sobol index is a bootstrap over the evaluated design, 1,000 resamples, so that two indices estimated from the same evaluations keep the correlation they share rather than being treated as independent; the screens it served are not reported as evidence (see [Sensitivity Screens](#sensitivity-screens)).

Several tables in the companion paper also carry a 10th-to-90th-percentile range, and the campaign time series figures a median with an interquartile band. Those are the empirical spread across replications rather than an interval on the mean, and none of the expressions above derives them. The quartile band is shown where the question is what a campaign looks like, because an interval on the mean narrows as replications are added and would imply an agreement between campaigns that the replications do not show.

### Pairing Arms on a Control Seed

Every experiment the [Protocol Matrix](#protocol-matrix) marks as paired runs its arms under one control seed, so replication $i$ of each arm draws the same per-replication seed and the arms are paired by replication. Pairing on a seed is not common random numbers in the sense of one casualty stream run through two configurations [[10]](#references). `simmer` draws service times and routing probabilities from one global stream in the order events occur, so a configuration change that moves any event shifts every draw after it, and the arrival streams, scaled by an effective force size that trajectory outcomes feed back into, diverge with it. The variance of a paired difference is $\sigma_1^2 + \sigma_2^2 - 2\rho\sigma_1\sigma_2$, so the pairing narrows an interval only to the extent that the correlation $\rho$ between two arms' responses within a replication is positive.

That correlation is measured rather than assumed. The table takes every response of the tracked per-replication files of six of the paired experiments, at both casualty intensities, each arm against the experiment's reference arm; at 30 replications sampling alone places 95% of correlations between $-0.36$ and $+0.36$.

| Experiment | Correlations | Range | Median | Outside $\pm 0.36$ |
|---|---|---|---|---|
| R2B pre-open hold window | 14 | $+0.11$ to $+0.39$ | $+0.25$ | 1 |
| Post-operative intensive care gate | 18 | $-0.38$ to $+0.55$ | $+0.08$ | 2 |
| Evacuation policy sweep | 115 | $-0.34$ to $+0.35$ | $-0.03$ | 0 |
| Surgical team establishment sweep | 128 | $-0.31$ to $+0.54$ | $-0.03$ | 8 |
| R2E intensive care bed establishment sweep | 232 | $-0.42$ to $+0.58$ | $+0.01$ | 10 |
| Priority 1 triage share sweep | 274 | $-0.36$ to $+0.46$ | $-0.03$ | 6 |

Across all 781 the median is $-0.01$ and 27 fall outside the band, fewer than the one in twenty that chance alone would place there. The arms of every experiment but one are therefore uncorrelated within replication, and the hold window's correlate only weakly, its arms sharing their stream until the first hold. A paired interval remains valid, the paired $t$ test assuming nothing about the correlation, and the `reps_needed` column of each paired-difference file is computed from the paired standard deviation and so is correct; but the pairing is not what makes a 30-replication design sufficient, and an unpaired interval on the same runs would be about as narrow.

### Queue and Occupancy Measurement

A resource pool's queue and occupancy are measured on the pool as a whole, one pool per bed type at each facility (the R2B holding beds, the R2E intensive care beds, the ambulance fleet), and never as an average over its individual beds or vehicles. The monitor records each bed separately, so a pool's total queue is in none of its rows; `pool_queue_steps()` (`R/queue_series.R`) recovers it by differencing each bed's series into changes and accumulating them in time order, and the comparative scenarios, the campaign time series, the policy sweeps and the capacity sweeps all read that one estimator. Occupancy divides the pool's time-weighted count of units in use by the units established, counted from the configuration by `pool_establishment()` because a unit never seized has no monitor row and would otherwise leave the denominator.

Where the model places a casualty rather than queueing it for a bed, saturation has no queue to measure, and is measured instead as the overflow census: the number of casualties cared for without a bed at each point of care (R2B reception, R2B wait for the evacuation vehicle, R2E post-operative stays, R2E pre-flight care and R2E staging for flight). Each point is an unlimited resource per team, so its census is the server count, and `overflow_window_census()` (`R/queue_series.R`) reads it with the same estimator as a pool's queue, zero where no casualty reached it. Every experiment that reports a bed pool's queue reports the census of each point over the same window, and the stability classification below applies to a census as to a queue. The R2E intensive care queue is then zero by construction, and the R2E and R2B holding queues count only the convalescents retained to queue for a bed.

Queue and occupancy are measured over the campaign's closing 90 days, the window `CAPACITY_SWEEP_WINDOW_DAYS`, `SCENARIO_WINDOW_DAYS` and `POLICY_WINDOW_DAYS` each state. The question those responses answer is what the system settles to, and an average over a whole campaign mixes a settled system with one still filling. A campaign shorter than the window is measured over its whole length. Responses that accumulate, namely returns to duty, deaths of wounds, operations and national support base demand, are campaign totals and rates over the full horizon. The campaign time series is the one place the build-up is itself the finding, and it is drawn over the whole campaign.

### Replication Count and Resolution

How many replications an experiment needs depends on the spread of its response, and the responses this model reports differ by orders of magnitude in how many events they accumulate. A mean queue integrates over every arrival and departure at a resource across the measurement window. A died-of-wounds count rests on a handful of events per campaign.

The best determined spread available for this model is on the treated-cohort died-of-wounds rate, the rate among casualties reaching R2B or R2E, which `tests/checks/check_dow_calibration.R` measures at the sustained horizon over three independent measurements of ten 360-day replications (`data/calibration/dow_calibration.csv`). Its per-replication standard deviation, recovered from the tracked interval, is 0.0023 under the shipped configuration and 0.016 under `high_intensity`. Setting the half-width of the interval above equal to a target and solving for $n$ gives the counts a given resolution requires under the shipped configuration.

| Target 95% half-width | Replications required |
|---|---|
| 0.15 percentage points | 10 |
| 0.10 percentage points | 22 |
| 0.05 percentage points | 85 |

The 30-replication mortality figures at the sustained horizon therefore carry roughly $\pm 0.09$ percentage points at the moderate casualty intensity and $\pm 0.6$ at the high, against rates near half a per cent and near six per cent respectively. That is enough to separate the two intensities, whose rates differ about tenfold, and to resolve a moderate-intensity difference between two configurations of about an eighth of a percentage point, the interval on a difference between uncorrelated arms being wider than that on one arm by a factor of about $\sqrt{2}$ (see [Pairing Arms on a Control Seed](#pairing-arms-on-a-control-seed)). The calibration check pools its three measurements rather than reporting one, so that the tracked figure does not rest on a single seed vector.

A comparison between two configurations is sized the same way on the paired difference, $n = (z_{0.975}\,s_d/h)^2$ with $s_d$ the standard deviation of the per-replication difference, and the tracked paired-difference files carry the resulting count for every response in their `reps_needed` column. Thirty replications is the default for the sustained-operations experiments. Where a response needs more than that for its target half-width, the experiment reports the count it needs rather than claiming resolution, so an unresolved effect can be costed before it is re-run.

### Warm-up Classification

No warm-up period is discarded from any observation window. Discarding one removes the settling-in behaviour a model shows before it reaches steady state, which is worth doing only where steady state is the quantity of interest [[11]](#references). This is a terminating simulation with a fixed campaign length and a genuinely empty start, so the opening period is part of the quantity of interest rather than a transient to be removed: a deploying health system really does start empty, and how it copes while filling is a planning question in its own right.

That classification is supported rather than assumed. The Welch graphical diagnostic, run over ten 90-day replications, shows the behaviour a terminating model is expected to show, and `scripts/run_warmup.R` re-runs it on demand.

![Welch plot of the R2E post-operative overflow census cumulative moving average](../images/welch_plot_post_op_overflow.png)

The cross-replication cumulative moving average of the R2E post-operative overflow census, the casualties cared for after surgery without an intensive care or holding bed, keeps moving to the end of the run rather than settling onto a level, which is the behaviour of a terminating simulation. It is also re-derived at the sustained-operations horizon, twelve times the experiments' own, by two diagnostics defined under [Classifying Stability](#classifying-stability) and [The Welch Diagnostic at Length](#the-welch-diagnostic-at-length), whose results the companion paper reports.

---

## The Sustained-Operations Horizon

<small>[Return to Top](#contents)</small>

The experiments of the companion paper originally ran for 30 days, a window inherited from the campaign the baseline models rather than chosen by measurement. A window that short cannot distinguish a system in equilibrium at a given load from one thirty days into a divergence, and the model has responses of both kinds. This section defines the sustained horizon of 360 days, the protocol that measures it and the way a response's stability is classified from it. Every replicated experiment now runs at that horizon except the force regeneration comparison and the sensitivity screens; the protocol matrix under [Experimental Designs](#experimental-designs) states which, and the companion paper reports what the long horizon shows.

### The Protocol

<!-- PROTOCOL days=360 -->
<!-- PROTOCOL replications=30 -->
<!-- PROTOCOL block_days=30 -->
Thirty replications of a 360-day campaign at control seed 42, at each of the two casualty intensities, under the shipped default establishment and the shipped default configuration. Results are reported as means over twelve consecutive 30-day blocks. Invoked as:

```
Rscript scripts/run_long_horizon.R --refresh-baseline
```

**Force regeneration is part of the protocol, not a default it inherits.** With reinforcement disabled, arrival rate is proportional to effective force size, so a long run loses combat power and casualty arrivals decay with it; that measures a force being consumed rather than a system under sustained load, and the two are different questions that the same duration answers differently. The protocol runs at the shipped 7-day reinforcement cycle, which holds the force near establishment. The companion paper reports the arrival stream across the campaign, which is what establishes that any movement in a downstream response is the system's and not the stream's.

**One long run answers the question for every shorter horizon, in distribution rather than run for run.** Each block's mean is computed from that block's days alone, so twelve block means come out of one run at no extra cost and running separate durations would cost several times as much to say the same thing. What the reduction does not give is that block one of a long run reproduces a standalone 30-day run at the same seed. It does not. The arrival streams are force-size-reactive closures sampled by thinning, as set out under [The R2B Pre-Open Hold Window](#the-r2b-pre-open-hold-window), over the horizon the run requests, so changing the horizon changes the draws and two runs of different length at one control seed diverge from their first arrival. Block one is therefore a valid sample of the 30-day window and not the same campaign as a 30-day experiment, which is why the protocol compares block means across thirty replications rather than one run against another.

`tests/checks/check_long_horizon_protocol.R` asserts both halves of that: that reducing one run's monitors over a shorter horizon reproduces the shorter horizon's days exactly, which is the property the block means rest on, and that a long run and a short one at one seed are different campaigns, so the stronger claim cannot be reinstated from the shape of the block means.

**Each replication is reduced before the next begins.** `run_long_horizon()` (`R/long_horizon.R`) reduces a finished replication to a daily series inside the forked worker that produced it and discards the monitoring data there, so the parent process holds the series rather than the monitors. Peak memory is then set by one replication rather than by their sum: measured across the process tree, a full protocol run holds at about 2.7 GB. The reduction is not an optimisation of a working arrangement but the thing that makes the run possible, the unreduced monitoring set at this horizon and replication count being some two orders of magnitude larger than any analysis of it needs.

The responses the protocol covers are the queue and the occupancy of each of five bed pools, and three system quantities: casualty arrivals, deaths of wounds, and the strategic evacuation backlog, this last being the number of casualties whose evacuation had been decided and who had not yet departed. The tracked evidence set is `data/long_horizon/`.

### Classifying Stability

<!-- STABILITY late_from_block=6 -->
A response's stability is classified from its block means rather than read off a figure. The trend is estimated over the **late half** of the horizon, which this paper takes as the middle 30-day block and every block after it: blocks 6 to 12 of the twelve at 360 days, days 151 to 360, so seven blocks rather than six (`late_window_blocks()`). It is estimated there rather than over the whole horizon because a response decaying from an opening transient to a steady level and one growing without bound both have a non-zero slope across the whole horizon and are the two cases the classification exists to separate. A run starts from an empty system, so a decaying opening is expected and is not evidence against convergence; what distinguishes the two is whether the response is still moving once that opening has passed. A response is reported as converged where the late slope's interval spans zero, or where it does not but the drift is under one percent of the response's own late level per block; as drifting otherwise; and as degenerate where it never moved at all, which carries no information about convergence and would otherwise be reported as a perfectly determined zero trend. The drift is expressed per 30-day block as a fraction of the late level.

The late slope is estimated with the replication as the unit of analysis. An ordinary least squares line is fitted to each replication's own late-half block means, and the slope reported is the mean of those per-replication slopes with the Student $t$ interval across replications that [Interval Methods](#interval-methods) defines; the late level is the mean of the cross-replication late block means. A single fit to the cross-replication block means would give the same point slope but take its interval across seven blocks whose values are serially correlated, a queue carrying from one block into the next, and so would understate or overstate the uncertainty according to how the blocks happened to fall. Where a measurement holds one replication, the classification falls back to the fit to that replication's block means. `classify_stability()` (`R/long_horizon.R`) implements the rule, and `tests/checks/check_statistical_method.R` asserts it on constructed series whose answer is computable by hand.

Spanning zero is a statement about what the replications can resolve and not about the response. A trend of the size that marks a drifting response can span zero at a small level when the replications are few, and a response is then classified as converged because no trend is detectable, not because none exists. The point estimate is therefore reported beside the classification so that the two can be read together. For the same reason a response whose interval bound lies close to zero can change class with the window's first block, starting the window a block later or earlier, and such a classification is borderline rather than established.

For a converged response the classification also reports the first block from which the response never again leaves a band around its late level, the band being two standard deviations of its own variation across the late blocks. Scaling the band to the response's own variation rather than to its level is what makes the statement comparable across a queue averaging half a casualty and one averaging fifty, and it is the form the question takes: whether the opening blocks are distinguishable from the ordinary variation the response shows once settled.

For a drifting response no warm-up period exists to be measured. Welch's procedure presumes the response converges to a steady state whose initial transient is being removed, and a response with no steady state does not satisfy that premise: a period chosen for it would not be a transient being discarded but an arbitrary truncation of a trend. A drifting response is therefore reported as having no steady state rather than as having a warm-up period of zero, which is a different claim.

`WARM_UP_DAYS` remains 0, and the basis for it is the one given under [Warm-up Classification](#warm-up-classification): nothing is discarded because the experiments are terminating simulations with a fixed campaign length and a genuinely empty start, so the opening period is part of the quantity of interest rather than a transient to be removed. The classification bears on that decision by showing whether discarding an opening period would remove a transient or real campaign behaviour, not by supplying the reason for the decision.

The same fit supplies the rate at which a drifting pool falls behind. A queue whose block means rise by $b$ casualties from one block to the next is growing by $b/30$ casualties a day, because a block is 30 days, and that rate is the throughput the pool is short by while it grows. The shortfall per day is therefore the mean per-replication late-half slope divided by the block length, and its interval is that slope's Student $t$ interval across replications divided by the same length. Utilisation is estimated separately: each replication's occupancy is averaged over the closing 90 days and the 95% Student $t$ interval is taken across replications. A ratio of the queue lengths of the two intensities depends on the campaign length whenever one of them is still growing, since a high-intensity closing-window mean keeps rising with the horizon while a settled moderate-intensity mean does not, whereas the shortfall per day is a rate that the horizon does not rescale. `tests/checks/check_results_tables.R` asserts both estimators on inputs whose answers are computable by hand: a slope of 30 casualties per block is one casualty a day, and the closing mean is taken over the last days of each replication separately.

### The Welch Diagnostic at Length

The block classification answers the warm-up question the protocol was written to answer, but with an estimator the original 90-day diagnostic did not use: a block mean, which forgets the opening transient once it has passed. The cumulative moving average Welch's procedure is usually read from never forgets it, carrying every early day for the whole length of the series, so the two estimators can disagree in a response's favour and neither substitutes for the other. `compute_long_horizon_cma()` (`R/warmup.R`) computes the second estimator directly from the tracked daily series, at the horizon and replication count the protocol documents, for the two R2E responses the block classification finds closest to the boundary at moderate intensity: the post-operative overflow census and the holding queue.

The two readings answer different questions and both can be correct. `classify_stability()` asks whether the late blocks have stopped moving relative to their own spread, while the cumulative average answers a slower question, how far the whole run's history still pulls its own average away from the level the response has reached. The sustained-horizon warm-up classification rests on both rather than on the block reading alone.

`scripts/render_long_horizon_warmup.R` renders the diagnostic from the tracked `data/long_horizon/long_horizon_series.csv.gz` alone, running no simulation of its own, and writes the tracked `images/welch_plot_long_horizon.png` and `data/long_horizon/long_horizon_welch_cma.csv` under `--refresh-baseline`. `tests/checks/check_long_horizon_warmup.R` asserts the cumulative-average arithmetic on a constructed series whose answer is computable by hand, that the tracked reduction reproduces from the tracked series rather than standing as a second and independent claim about it, and that every reading the companion paper states matches the tracked reduction.

![Cumulative moving average of the mean R2E holding bed queue and post-operative overflow census against simulation day, at moderate and high casualty intensity](../images/welch_plot_long_horizon.png)

The cumulative moving average of the R2E holding queue and post-operative overflow census over the sustained horizon, one panel per casualty intensity and one line per response.

### The Checks That Defend These Properties

Each property above is asserted by a regression check that runs on every pull request, so a change to the framework that broke one would fail the gate rather than silently altering every interval the project reports.

| Property | Check |
|---|---|
| A replication is a pure function of its seed, and each replication is given a distinct seed | `tests/checks/check_replication_independence.R` |
| A measurement depends on its control seed alone, repeats at that seed, and leaves the caller's generator as it found it | `tests/checks/check_measurement_reproducibility.R` |
| No step of a replication depends on the process it runs in: casualties waiting for one resource are served in an order set by their own attributes, never by a wake whose order the simulation library takes from memory addresses | `tests/checks/check_reception_order.R` |
| A configuration error inside a sweep, a screen or the scenario runner leaves the global configuration at its pre-call values | `tests/checks/check_config_restore.R` |
| The analysis pipeline is idempotent and does not advance the caller's random number stream | `tests/checks/check_analysis_idempotence.R` |
| A paired difference is adjusted by Holm's procedure within its experiment, and a response's stability is classified from one late-half slope per replication | `tests/checks/check_statistical_method.R` |
| A run losing any replication stops rather than reporting the survivors, and a count that is reported is the count that contributed | `tests/checks/check_replication_loss_reporting.R` |

### A Replication Lost to Its Host

A replication whose worker process is killed outright, which on a memory-constrained host is the way one fails, cannot be recovered. **A run that loses any replication stops rather than reporting the survivors.**

The alternative is tempting and was rejected on inspection. Losing two of fifty looks like a smaller sample rather than a spoiled one, the survivors remaining independent draws, and on that reading the cost is precision alone and the interval reports it honestly. That reasoning assumes the replications that die are a random subset of those dispatched, and nothing here establishes it. A worker is killed because the host exhausted its memory, the operating system takes the largest process, and a replication generating more casualties carries more monitoring data than one generating fewer. The losses therefore skew toward the heavier campaigns, and the survivors are biased low on queue depth, occupancy and mortality, which are the responses this model exists to report. No interval computed from the survivors reveals that, an interval describing only the spread of what survived.

How large the bias would be has not been measured, and it is bounded: the response-dependent part of a replication's footprint is a few megabytes of monitoring data against a fixed cost per call of roughly 175 MB, so most of what the killer weighs is the same for every replication. That consideration points to a small effect. A second one, that losses arrive in batches mixing heavy campaigns with light ones, no longer holds: the dispatcher now gives each replication its own process rather than pre-dividing them among workers, so a loss is exactly one replication and carries whatever that replication's size implied. The case for a small bias is therefore narrower than it was, resting on the fixed cost alone, which is the more robust of the two arguments but is now unaccompanied. Neither makes the bias zero, and a published interval should not rest on an unmeasured assumption pointing in the unfavourable direction.

The threshold is a parameter rather than a prohibition. A caller who would rather lose one design point than lose a four-day sensitivity screen can raise it at the call site, which makes that an explicit choice on a run whose cost justifies it rather than a silent default on every run.

Every count this document and its companion paper carry is the count that contributed, not the count requested. The two are the same on a run that loses nothing, which is now the only run that reports at all unless a caller has deliberately accepted otherwise. `run_replications()` returns both so that a caller cannot report one while computing from the other, which is the form the original defect took: the metrics came from the survivors and the label came from the request.

---

## Which Published Figures Rest on a Tracked Evidence Set

<small>[Return to Top](#contents)</small>

A figure in a paper is only as auditable as the measurement behind it. This section records which of the companion paper's experiments keep that measurement in the repository, the rule deciding which must, and the reasoning behind two decisions that would otherwise be taken again per experiment.

### The Rule

**A published figure requires a tracked evidence set when it is the reduction of more than one run of the model.** Anything a reader cannot recover by opening a configuration file or the tracked seed-42 baseline, and can recover only by re-running the simulation, has to be kept, because re-running it is not auditing it: the reader would be checking their environment against the authors' rather than the results paper against its evidence.

Three kinds of figure the results paper prints are therefore exempt. A configured value, such as an establishment size or a distribution parameter, is recoverable from `env_data.json`, which is tracked. A single-run figure is recoverable from the tracked seed-42 baseline under `data/seed42/` and `images/`, which `tests/checks/check_baseline_reproduction.R` asserts reproduces byte for byte. And a figure that restates a measurement another section already tracks, rather than reporting one of its own, belongs to that section's evidence set and is checked there.

A tracked evidence set is not sufficient on its own. The section it backs can still drift away from it, which is what happened to the national support base section between two pull requests, printing a figure four times too small while the tracked measurement stood unchanged beside it. So each backed experiment also carries a protocol check asserting three things: that the protocol constants the code holds equal the ones this document states, that the tracked set is the experiment those constants describe, and that every figure the results paper prints from it matches the tracked measurement. Each of those checks ends with an assertion against an input whose answer is computable by hand, because the first three would all hold for two copies of one error.

### The Audit

<!-- EVIDENCE AUDIT TABLE -->
| Published experiment | Tracked evidence set | Protocol check |
|---|---|---|
| Comparative scenario analysis | `data/scenarios/` | `check_scenario_protocol.R` |
| Campaign time series | `data/time_series/` | `check_time_series_figures.R` |
| Sustained-operations horizon | `data/long_horizon/` | `check_long_horizon_protocol.R`, `check_long_horizon_warmup.R` |
| Transport fleet-size sweep | `data/sweeps/` | `check_capacity_sweep_protocol.R` |
| Forward holding frontier | `data/sweeps/` | `check_capacity_sweep_protocol.R` |
| R2B holding capacity and evacuation threshold sweep | `data/sweeps/` | `check_capacity_sweep_protocol.R` |
| National support base demand and the airlift schedule | `data/airlift/` | `check_airlift_protocol.R` |
| Role 4 bed demand | `data/role4_demand/` | `check_role4_demand_protocol.R` |
| Strategic airlift collapse | `data/airlift/` | `check_airlift_collapse_protocol.R` |
| Evacuation policy and holding establishment sweeps | `data/policy/` | `check_policy_sweep_protocol.R` |
| Forward surgical saturation release sweep | `data/policy/` | `check_policy_sweep_protocol.R` |
| Surgical team establishment sweep | `data/surgical_teams/` | `check_surgical_sweep_protocol.R`, `check_surgical_roster.R` (mechanism) |
| R2E intensive care bed establishment sweep | `data/icu_beds/` | `check_icu_bed_sweep_protocol.R` |
| R2E operating theatre establishment sweep | `data/ot_beds/` | `check_ot_bed_sweep_protocol.R` |
| Surgery and post-operative bed sweep | `data/post_op_capacity/` | `check_post_op_capacity_protocol.R` |
| R2B second theatre sweep | `data/r2b_theatre/` | `check_r2b_theatre_protocol.R` |
| Surgical package sweep | `data/surgical_package/` | `check_surgical_package_protocol.R` |
| Critical-care places per sortie sweep | `data/airlift_places/` | `check_airlift_places_protocol.R` |
| Post-definitive intensive care share sweep | `data/post_definitive/` | `check_post_definitive_sweep.R` |
| Forward evacuation delay sweep | `data/evac_delay/` | `check_evac_delay_sweep.R` |
| The R2B pre-open hold window | `data/hold_window/` | `check_hold_window_protocol.R` |
| The post-operative intensive care gate | `data/icu_gate/` | `check_icu_gate_protocol.R`, `check_icu_gate_switch.R` (mechanism) |
| Casualty surge event stress test | `data/casualty_surge/` | `check_casualty_surge_protocol.R`, `check_casualty_surge_kia_split.R` (mechanism) |
| Morris and Sobol sensitivity screens (set aside, not evidence) | `data/sensitivity/` | `check_sensitivity_protocol.R`, `check_screen_cache.R`, `check_screen_order.R`, `check_surgery_delivery_response.R`, in the weekly slow suite (design, cache and the delivery response) |

Every replicated experiment has a tracked evidence set. The sensitivity screens keep theirs as the provenance of the statement under [Sensitivity Screens](#sensitivity-screens), the screens themselves no longer being reported as evidence.

Each protocol check ends with an assertion against an input whose answer is computable by hand, so that a table agreeing with its summary is not two copies of one error. The mechanism checks (`check_icu_gate_switch.R`, `check_casualty_surge_kia_split.R`) stay alongside the protocol checks that cover the same experiment, each covering a mechanism rather than magnitudes; neither is subsumed by its protocol check.

Two kinds of published figure are exempt under the rule and are recorded so that a later reader does not put them back on the list. The theatre queue clearance statistics the companion paper quotes in prose are the campaign time series measurement read in prose, and `tests/checks/check_time_series_figures.R` asserts each percentage against `data/time_series/`. The surgical team utilisation figures the companion paper quotes for the extended-coverage option are seed-42 single-run readings, recoverable from the tracked baseline and not a replicated measurement of their own.

The plotted images follow the same rule as the numbers they illustrate. Every image the companion paper references is written by a render script that reads a tracked CSV under `data/` and runs no simulation: `scripts/render_sweep_figures.R` draws the sweep, comparison and surge figures from the evidence sets, and the paper figures, the campaign time series and the Morris plots each have their own render-only script. Each script declares the images it writes in `# RENDERS:` marker comments, and `tests/checks/check_figure_provenance.R` fails when an image the paper references has no declaring script, when the sweep renderer needs the model to run (it is executed with simmer never loaded), or when a re-rendered sweep figure or the care-state worked example differs at all from its tracked copy, so a figure cannot be left drawn from superseded evidence or parameters. A change to a title, label or layout therefore costs seconds rather than a repeat of the measurement.

### Why the Checks Do Not Share a Table Parser

Several protocol checks now hold a near-identical parser for a markdown table in the companion paper: locate an HTML comment marking the table, split its rows on pipes, and read the leading figure out of each cell. `scripts/render_paper_figures.R` holds a sixth, which reads its tables by heading rather than by marker because it renders them rather than checking them. Factoring the five into one sourced file would stop the copies drifting apart, and the reasoning for keeping them apart is recorded here so that it is not relitigated each time a sixth check is written.

They stay apart. A regression check earns its place by failing independently, and five checks reading one parser fail together: a defect in the shared file would report the same wrong answer in every section at once, which reads as a real drift across the whole paper and would most likely be investigated as one. The parsers are also not as identical as they look, the tables differing in whether their first column is a label or a swept value and in whether a cell can legitimately carry no figure, so a shared helper would accumulate the arguments needed to cover each caller and would end up harder to read than the copies it replaced. The duplication is real and is accepted as the price of independence.

That reasoning does not extend to the code under test. Where two checks need the same estimator, they source the module holding it, `R/queue_series.R` and `R/censoring.R` being the two this project already shares that way, because there the point is precisely that two published figures of the same name are one quantity.

---

## Experimental Designs

<small>[Return to Top](#contents)</small>

Each design below states its replication count, its campaign horizon, its control seed and the parameters it overrides. Three conventions hold throughout unless a design says otherwise. Every run is a complete campaign from an empty system, of the horizon the design states. Every run uses the shipped default establishment, the element, bed, team and transport fleet counts defined in the `elms` structure of `env_data.json`, which no scenario profile can override. And every arm of a comparison differs from the shipped default configuration in the named parameters alone, so that the difference between two arms is attributable to those parameters.

A control seed is the seed given to the framework, from which the per-replication seeds are drawn. Two arms run at the same control seed therefore share their per-replication seeds without sharing their realised casualty streams, for the reason set out under [The R2B Pre-Open Hold Window](#the-r2b-pre-open-hold-window) below.

### Protocol Matrix

The matrix sets every experiment beside the others on the six properties a comparison across them depends on. The configuration is the part that is easiest to misread, because the casualty-intensity profiles of the comparative scenario analysis are not the configuration most sweeps run under: the sweeps run the shipped default, whose casualty load is comparable to moderate intensity. The estimator column states what each reduction measures, under the conventions of [Queue and Occupancy Measurement](#queue-and-occupancy-measurement).

| Experiment | Configuration | Horizon | Replications | Arms or points | Pairing | Estimator and interval |
|---|---|---|---|---|---|---|
| Comparative scenario analysis | `moderate_intensity`, `high_intensity` | 360 d | 30 per profile | 2 profiles | each profile seeded afresh | pool queue, closing 90 d (whole campaign at 30 d); Student $t$ |
| Campaign time series | the same two profiles | 360 d | 30 per profile | 2 profiles | each profile seeded afresh | pool queue in four-hour bins; median and interquartile band |
| Sustained-operations horizon | the same two profiles | 360 d | 30 per profile | 2 profiles | each profile seeded afresh | daily series, 30-day block means; trend over the late half (days 151 to 360) |
| R2B pre-open hold window | default; `high_intensity` | 360 d | 30 per arm | 2 arms | one control seed, not one casualty stream | campaign counts; Student $t$, paired $t$ |
| Post-operative intensive care gate | default; `high_intensity` | 360 d | 30 per arm | 2 arms | one control seed | counts and pool occupancy, closing 90 d; Student $t$, paired $t$ |
| Forward holding frontier | default; `high_intensity` | 360 d | 30 per arm | 7 arms | unpaired | pool queue and occupancy, closing 90 d; Student $t$ |
| R2B holding capacity and evacuation threshold | default; `high_intensity` | 360 d | 30 per point | 15 grid points | unpaired | pool queue and occupancy, closing 90 d; Student $t$ |
| Transport fleet-size sweep | default; `high_intensity` | 360 d | 30 per point | 9 per configuration | unpaired | fleet pool queue and occupancy, closing 90 d; Student $t$ |
| National support base demand and the airlift schedule | default and both profiles | 360 d | 30 per configuration | 13 configurations | one control seed per configuration | per-replication reductions; Student $t$ |
| Role 4 bed demand | both profiles; moderate with six cancellation probabilities | 360 d | 30 per configuration | 8 configurations | one control seed per configuration | daily census, mean, peak and closing 90 d; Student $t$ |
| Strategic airlift reliability | default; `high_intensity` | 360 d | 30 per arm | 6 arms | one seed vector | collapse classification per route, late-half trend; exact binomial |
| Evacuation policy sweep | default | 360 d | 30 per arm | 5 policies | one seed vector | closing-window state and totals; Student $t$, paired $t$ |
| R2E holding establishment sweep | default, 21-day policy | 360 d | 30 per arm | 4 establishments | one seed vector | closing-window state and totals; Student $t$, paired $t$ |
| High-intensity policy by establishment grid | high intensity | 360 d | 30 per cell | 5 policies by 4 establishments | one seed vector | closing-window state and totals; Student $t$, paired $t$ against the shipped cell |
| Forward surgical saturation release sweep | default; `high_intensity` | 360 d | 30 per arm | 9 thresholds | one seed vector | closing-window state and totals; Student $t$, paired $t$ |
| Surgical team establishment sweep | default; `high_intensity` | 360 d | 30 per arm | 5 arms | one control seed, not one casualty stream | closing-window queue and campaign counts, daily queue classified; Student $t$, paired $t$ |
| R2E intensive care bed establishment sweep | default; `high_intensity` | 360 d | 30 per arm | 5 arms | one control seed, not one casualty stream | closing-window queues and campaign counts, daily queue classification; Student $t$, paired $t$ |
| R2E operating theatre establishment sweep | default; `high_intensity` | 360 d | 30 per arm | 5 arms | one control seed, not one casualty stream | closing-window queues and campaign counts, daily queue classification; Student $t$, paired $t$ |
| R2B second theatre sweep | default; `high_intensity` | 360 d | 30 per arm | 4 arms | one control seed, not one casualty stream | closing-window queues and occupancy, campaign counts, daily queue classification; Student $t$, paired $t$ |
| Surgical package sweep | `high_intensity` | 360 d | 30 per arm | 6 arms | one control seed, not one casualty stream | closing-window queues and occupancy, campaign counts, daily queue classification; Student $t$, paired $t$ |
| Critical-care places per sortie sweep | default; `high_intensity` | 360 d | 30 per arm | 8 arms | one control seed, not one casualty stream | closing-window backlog and occupancy, campaign counts, per-campaign collapse; Student $t$, paired $t$, exact binomial |
| Priority 1 triage share sweep | default; `high_intensity` | 360 d | 30 per arm | 4 shares | one control seed, not one casualty stream | closing-window queues and campaign counts, daily queue classification; Student $t$, paired $t$ |
| Post-definitive intensive care share sweep | default; `high_intensity` | 360 d | 30 per arm | 4 shares | one control seed, not one casualty stream | closing-window queues and occupancy, campaign counts and holding bed-days, daily queue classification; Student $t$, paired $t$ |
| Forward evacuation delay sweep | default; `high_intensity` | 360 d | 30 per arm | 7 delays | one control seed, not one casualty stream | closing-window queues and campaign counts, daily queue classification; Student $t$, paired $t$ |
| Damage control rate sweep | default; `high_intensity` | 360 d | 30 per arm | 4 arms | one control seed, not one casualty stream | closing-window queues and campaign counts, daily queue classification; Student $t$, paired $t$ |
| High-intensity mortality under Okinawa's flow and capacity | `high_intensity` | 360 d; 82 d | 30 per arm; 3 measurements of 50 | 7 arms | one control seed, not one casualty stream; one control seed per measurement | campaign counts and closing-window queues, daily queue classification; pooled per-replication rate; Student $t$, paired $t$ |
| Treated-cohort mortality at the anchor horizons | default and both profiles | 30 d (Ajax Bay), 82 d (Okinawa) | 3 measurements of 50 | 3 profiles | one control seed per measurement | pooled per-replication rate; Student $t$ |
| Treated-cohort mortality at the sustained horizon | default and both profiles | 360 d | 3 measurements of 10 | 3 profiles | one control seed per measurement | pooled per-replication rate; Student $t$ |
| Casualty surge event stress test | default and `high_intensity`, injection on or off | 360 d | 30 per arm | 2 arms | independent seeds per arm | campaign counts and died-of-wounds rates; Student $t$ |
| Force regeneration under reinforcement | the same two profiles | 30 d | 15 and 12 | 2 per profile | independent | daily volume, least-squares trend |
| Morris elementary effects screen (set aside) | default | 360 d | 4 per point | 1,600 points | unpinned, seeded per point | $\mu^*$ and $\sigma$ per response |
| Sobol variance decomposition (set aside) | default | 360 d | 4 per point | 1,056 points | unpinned, seeded per point | total-order index; bootstrap |

The horizon and the replication counts in the matrix are the values the code holds and the protocol checks assert. One design stays at 30 days: the force regeneration comparison, which measures the daily casualty volume a reinforcement cycle sustains rather than a health system response and is not re-measured here. The sensitivity screens run at 360 days with fewer replications per point and a smaller Sobol sample than their 30-day predecessors, for the reasons given under [Sensitivity Screens](#sensitivity-screens).

The matrix makes explicit three differences that determine whether two tables can be read side by side. A table from the scenario comparison and one from a sweep describe different configurations, intensity profiles against the shipped default. A table measured over a closing window and one averaged over the whole campaign describe a settled system and a filling one. And a table of means across replications and one of pooled proportions have different units of analysis, which is why the interval method is stated in the last column.

### Comparative Scenario Analysis

<!-- SCENARIO days=360 -->
<!-- SCENARIO window_days=90 -->
<!-- SCENARIO replications=30 -->
<!-- SCENARIO seed=42 -->
<!-- SCENARIO profiles=moderate_intensity,high_intensity -->

30 replications of 360 simulated days per profile at control seed 42, under the shipped default establishment, the only overrides being those the scenario profile itself applies. Invoked as:

```
Rscript scripts/run_scenarios.R --refresh-baseline
```

The flag is the only way to write the tracked `data/scenarios/`, and it runs the protocol above rather than whatever arguments accompany it, so the tracked set and this design cannot diverge through a mistyped argument. Without it the runner writes under `outputs/` alone.

Eight files are written. Two carry the casualty totals, each casualty counted once although the monitor, read to include casualties still in care at the horizon, lists such a casualty twice, and the per-resource queue summaries the runner has always produced. Two more carry the per-pool queue comparison the companion paper prints, once per replication and once reduced to a mean and interval. The per-replication file is kept because a pool's interval cannot be recovered from per-bed summaries, the pool total being in none of the monitor's rows: it is reconstructed by differencing each bed's own series into changes and accumulating them in time order, then averaged over the closing window by the same step-function estimator the campaign time series uses. The published queue table and the queue-over-time figure therefore measure one quantity rather than two that happen to agree.

The remaining two files carry the mean queue and utilisation of the four transport holders, again once per replication and once reduced: the PMV Ambulance and HX2 40M fleets, shared across the brigade, and the evacuation crews integral to R2B and R2E. Both responses are time-weighted means over the closing window of the pool total, on the estimator above, utilisation being the units in use over the units established, counted from the configuration so that a unit never seized stays in the denominator. An evacuation crew is two medics seized together, each seizure taking the lead medic first, so a crew's queue and utilisation are read from its lead medic alone and the second medic, which would count the same crew twice, is excluded. The integral holders are reported at the shipped establishment and are not swept; the fleet-size sweep below varies the shared fleets only.

The last two files carry the casualty flows, once per replication and once reduced. Every casualty of a replication is classified by type (wounded in action, disease and non-battle injury, killed in action, read from the generator that created it), by the furthest echelon it reached (R1, R2B or R2E, a casualty routed past R2B counting as reaching R2E), by whether it passed through R2B and by its state on the last day, the first that applies of killed in action, died of wounds, returned to duty while awaiting airlift, returned to duty from the echelon recorded, evacuated to Role 4, awaiting airlift, and in care. Each casualty takes exactly one path, so a replication's flows sum to its casualty total, and a flow is reduced to its mean over every replication, a replication that did not produce it counting zero, with the Student t interval. The classification reads attributes the run already records and draws no random number, so adding it left every other file of the set unchanged. `tests/checks/check_casualty_flows.R` asserts the rules on hand-built casualties and the reconciliation with the casualty totals.

A scenario profile is a named set of overrides applied on top of the shipped default `env_data.json` parameters, resolved by `resolve_scenario()` (`R/scenario.R`). The two profiles are defined in the `scenarios` block of `env_data.json`. The `moderate_intensity` profile overrides nothing and is an explicit alias of the shipped default, so every experiment measured on the default and every experiment named `moderate_intensity` describes one configuration; the comparative experiments name it so that their two arms are labelled by intensity. Element, bed and transport fleet counts are structural configuration a scenario cannot override, and the died-of-wounds model is shared by design, so the profiles differ in WIA and KIA generation alone.

The profiles draw their casualty rates from the FORECAS projection study [[12]](#references), which selects a distribution family by battle intensity rather than by named conflict: lognormal incidence at moderate intensity, exponential at high. The base configuration carries Falklands-sourced casualty generation parameters together with died-of-wounds base rates and care multipliers set for the same campaign and era, so that the shipped mortality model does not attribute modern technique to a 1982 campaign. The `high_intensity` profile overrides the WIA and KIA generators alone and shares that mortality model, so a difference in died of wounds between the two profiles reflects the heavier load and the degraded care it produces rather than a different standard of care, and high-intensity mortality is a model output rather than a calibration target. Its triage priority split, disease composition and transport times are likewise the base configuration's, no intensity-specific source having been identified, as the profile's own `notes` field records.

A Vietnam-calibrated profile is missing for want of sources: FORECAS's Appendix A has no standalone Vietnam combat-troop wounded-in-action or killed-in-action distribution table, Table A.5 covering Vietnam disease and non-battle injury only, so there are no genuinely FORECAS-sourced Vietnam parameters to build one from.

### Campaign Time Series of Queue Length and Degraded Care

30 replications of 360 simulated days per casualty intensity at control seed 42, under the shipped default establishment and the same two scenario profiles as the comparative analysis above. The seed is set once before each intensity rather than once for the pair, so replication $i$ of one intensity draws the same per-replication seed as replication $i$ of the other. Invoked as:

```
Rscript scripts/render_time_series_figures.R --run --refresh-baseline --iterations 30 --days 360
```

Measurement and rendering are separated. The `--run` half executes the model and writes three aggregated series to `data/time_series/`: queue length per resource pool, replication and four-hour bin; the two clearance statistics per pool and replication; and the degraded-care rate per stage, replication and day. An invocation without `--run` reads those files and renders the figures from them alone, so both images are a function of tracked data rather than of a run that cannot be repeated, and re-rendering reproduces them byte for byte. Only the aggregated series is kept; the monitoring data behind it runs to hundreds of megabytes and nothing published derives from a single replication of it.

A pool's queue is not recorded by the simulation and cannot be read off any single monitor row, each bed's queue being monitored separately. It is recovered by differencing each bed's own series into changes and accumulating those changes in time order, which gives the exact pool total after every event rather than an interpolation of it. The binned value is then the time-weighted mean of that step function over the bin, computed from its cumulative integral, so a peak falling entirely inside a bin is carried by the bin's value; sampling the step function at the bin edges instead would report whatever the queue happened to be at one instant every four hours and would miss such a peak entirely.

The two statistics the companion paper quotes in prose, the share of the campaign a pool's queue stood empty and the longest unbroken run it did not, are computed from the unbinned step function, so neither depends on the bin width the figure is drawn at. The figures report the median across replications with the interquartile range around it rather than a mean with a confidence interval. The question they are drawn to answer is what a campaign looks like, and an interval on the mean narrows as replications are added, which would imply an agreement between campaigns that the replications do not show; the quartile band does not move with the replication count and is the spread itself.

`tests/checks/check_time_series_figures.R` defends the arrangement. It asserts that the tracked series covers every resource pool, pathway stage and casualty intensity the model defines at the stated replication count and horizon, that the clearance statistics are internally consistent, and that every clearance percentage the companion paper states in prose matches the tracked measurement. Those three compare two derived artifacts against one another and would pass on two copies of the same error, so the check also exercises the step-function estimators on inputs whose answers are computable by hand, which is the assertion that keeps the others from being circular.

### The R2B Pre-Open Hold Window

<!-- HOLD_WINDOW replications=30 -->
<!-- HOLD_WINDOW days=360 -->
<!-- HOLD_WINDOW seed=42 -->
<!-- HOLD_WINDOW arms=0,60 -->

30 replications of 360 simulated days per arm at control seed 42, under the shipped default configuration with one override, `r2b.surgery.pre_open_window_min` set to 0 in one arm against its shipped 60 in the other, on the sustained-operations protocol ([The Protocol](#the-protocol)). Invoked as:

```
Rscript scripts/run_hold_window.R --refresh-baseline
```

The flag is the only way to write the tracked `data/hold_window/`, and it runs the protocol above rather than whatever arguments accompany it, so the tracked set and this design cannot diverge through a mistyped argument. Without it the runner writes under `outputs/` alone. Three files are written: both arms' per-replication responses, each arm's own mean and interval, and the paired difference between arms for every response the published table prints.

The two arms are not the same realisation. A zero-window run and a 60-minute run at the same control seed share their per-replication seeds, but the first hold shifts `simmer`'s single global stream, and the arrival streams are force-size-reactive closures sampled by thinning [[13]](#references) whose rate the force regeneration loop feeds back from casualty event timing, so the two arms drift into different casualty streams from the first hold onward. Pairing on the control seed therefore removes little of the between-run variance, the arms' responses correlating only weakly within replication ([Pairing Arms on a Control Seed](#pairing-arms-on-a-control-seed)), and the paired difference in total casualties is reported alongside the other responses so that the size of that divergence is visible.

Two further limits apply to the design. The comparison was run at the shipped default configuration only, so it says nothing about the window under surge. And 60 minutes is a single point on a range the screening bounds take from zero to six hours.

### The Post-Operative Intensive Care Gate

<!-- ICU_GATE replications=30 -->
<!-- ICU_GATE days=360 -->
<!-- ICU_GATE window_days=90 -->
<!-- ICU_GATE seed=42 -->
<!-- ICU_GATE arms=0,1 -->

30 replications of 360 simulated days under the shipped default configuration, in two arms: the gate in force, and the gate disabled through `r2b.icu_gating.enabled` and `r2eheavy.icu_gating.enabled`, both set to zero, on the sustained-operations protocol. Disabling it reproduces the model as it stood before the gate existed, in that theatre entry does not depend on an intensive care bed being free; in both arms recovery is placed when the operation ends, in intensive care, a holding bed or overflow, so the gate's one effect is the deferral. The R2B gate applies only where the forward holding rule can place an operated casualty in R2B intensive care, so at the shipped rule, which holds nobody forward, the experiment's R2B arm has no effect and the comparison measures the R2E gate. Reconstructing the earlier arm as a configuration rather than as a code state is what makes the experiment repeatable after a later model change; `tests/checks/check_icu_gate_switch.R` asserts that the disabled arm carries no deferral and that the deferral is reachable when the gate is in force, so the first assertion is not vacuous. Invoked as:

```
Rscript scripts/run_icu_gate.R --refresh-baseline
```

The flag is the only way to write the tracked `data/icu_gate/`, and it runs the protocol above rather than whatever arguments accompany it, so the tracked set and this design cannot diverge through a mistyped argument. Without it the runner writes under `outputs/` alone. Three files are written: both arms' per-replication responses, each arm's own mean and interval, and the paired difference between arms for every response the published section reports.

This experiment and [The R2B Pre-Open Hold Window](#the-r2b-pre-open-hold-window) above are close enough in shape, a paired two-arm comparison at a fixed protocol, that a shared runner module was considered rather than building `R/icu_gate.R` separately. The two nonetheless differ in what each arm overrides and what each reduces to, `R/hold_window.R` reading casualty counts off single attributes and `R/icu_gate.R` reading a resource pool's occupancy off the monitor as well; on the same reasoning ["Why the Checks Do Not Share a Table Parser"](#why-the-checks-do-not-share-a-table-parser) above gives for keeping the protocol checks apart, a shared runner would accumulate the arguments needed to cover both callers and would end up harder to read than the two small modules it replaced. They stay apart, each following the other's arrangement without sharing its code.

Both arms run under one control seed, so each draws the same per-replication seeds and replication $i$ of one is paired with replication $i$ of the other. Replications within an arm remain independent of one another, each taking its own seed, so each arm's own interval is unaffected by the pairing across arms. The paired difference between arms is reported as well; it is valid but no more precise than an unpaired comparison, the two arms' responses being uncorrelated within replication ([Pairing Arms on a Control Seed](#pairing-arms-on-a-control-seed)).

The mortality mechanism was confirmed separately by a stress test that forced intensive care capacity to zero over a 90-day run. The degraded route then carries most casualties and produces measurable post-operative deaths, which establishes that the checkpoint fires as designed without establishing that the effect is quantitatively resolved at the died-of-wounds rates the moderate intensity profile is calibrated to.

### Forward Holding Decision Frontier

<!-- SWEEP forward_hold_replications=30 -->
<!-- SWEEP forward_hold_windows=0,120,240,480,1440,0,240 -->
<!-- SWEEP forward_hold_triggers=0,0,0,0,0,1,1 -->

30 replications of 360 simulated days per arm at control seed 42, under the shipped default configuration with the forward holding rule overridden per arm (`r2b.post_op_icu`). Five arms set a stability window of 0 (the shipped default), 120, 240, 480 and 1,440 minutes, applied to damage control and single-stage casualties alike, with the capacity trigger off. Two further arms hold the window at 0 and at 240 minutes with the capacity trigger on, so that a casualty is held on while R2E intensive care is saturated, up to the forward hold limit of 1,440 minutes the configuration ships. The three capacity sweeps share one horizon, replication count and control seed, the sustained-operations protocol, so that their tables are comparable. Run via:

```
Rscript scripts/run_forward_hold_sweep.R --refresh-baseline
```

The flag is the only way to write this sweep's copy of the tracked `data/sweeps/`, and it runs the protocol above rather than whatever arguments accompany it. It writes `r2b_forward_hold_frontier.csv` alone and leaves the transport sweep's file in the same directory untouched.

The rule itself is checked by `tests/checks/check_icu_time_conservation.R`, which asserts that a casualty's post-operative requirement is conserved across the two echelons on both surgical pathways and that the forward minutes follow the window, the capacity trigger and the hold limit, and by `tests/checks/check_forward_hold_switch.R`, which asserts that the shipped, disabled rule leaves the run's event log identical to a configuration that never carried it.

None of the three capacity sweeps keeps the per-replication responses behind its per-point mean, only the mean and its interval. `tests/checks/check_capacity_sweep_protocol.R` can therefore assert that each tracked interval is symmetric about its own mean where it is not clamped, that every mean lies inside its own interval and that not every bound sits on a clamp, but it cannot recompute the half-width from the replications. Recovering that would mean changing what both sweep functions return, which is a larger change than this evidence set needed; it is recorded here as a limit on what the check establishes rather than left to be inferred from the check's output.

### R2B Holding Capacity vs. Evacuation Threshold Sweep

<!-- SWEEP days=360 -->
<!-- SWEEP seed=42 -->
<!-- SWEEP window_days=90 -->
<!-- SWEEP hold_threshold_replications=30 -->
<!-- SWEEP hold_beds=5,7,10 -->
<!-- SWEEP evac_threshold_days=0,1,3,5,7 -->

30 replications of 360 simulated days per grid point at control seed 42, under the shipped default configuration with two overrides per point: R2B holding beds per unit set to 5 (shipped), 7 or 10, and `r2b.holding.evac_threshold` set to disabled (shipped, equivalent to 0), 1, 3, 5 or 7 days, the fifteen-point cross product of both axes. Each replication is drawn independently rather than paired, the same convention the two sweeps above it use.

`plot_r2b_hold_threshold_sweep()` (`R/analysis_sweeps.R`) sets the two axes differently, because they enter the model at different points. The bed count is an `elms` establishment, so `set_r2b_hold_beds()` edits the parsed configuration before `build_environment()` runs for that point, the same mechanism the transport fleet-size sweep above uses for its own `transports` counts. The evacuation threshold is a `vars` entry, so it is set on the already-built configuration directly, the same mechanism the forward holding frontier above uses for its own `vars` override. Run via:

```
Rscript scripts/run_hold_threshold_sweep.R --refresh-baseline
```

The flag is the only way to write this sweep's copy of the tracked `data/sweeps/` and the tracked `images/r2b_hold_threshold_sweep.png`, and it runs the protocol above rather than whatever arguments accompany it. It writes `r2b_hold_threshold_sweep.csv` alone and leaves the other two sweeps' files in the same directory untouched. Like them, it keeps only the mean and interval at each grid point rather than the per-replication responses behind it, the same limit on what `tests/checks/check_capacity_sweep_protocol.R` can establish that the paragraph above states for the other two.

**Why the parameter is swept as well as screened.** `evac_threshold` ships disabled, at zero, and disabling it changes the model qualitatively rather than by degree: the whole drawn convalescence is served forward rather than a bounded share of it. A Morris elementary effect computed across the first grid step, from a lower bound of zero to the next value tested, would measure that on/off transition rather than the threshold's magnitude, and the measured response bears this out rather than merely raising a theoretical concern: a single grid step, from disabled to a one-day threshold, reaches the queue's lowest swept value on its own, and the queue then rises back toward its disabled level as the threshold lengthens (the companion paper's account of the second option reports the values). Screening the parameter with a lower bound of zero would rank it by this step rather than by where a planner would actually set a threshold. The alternative the issue this sweep answers considered, a lower bound above zero, avoids the discontinuity but only by shipping a non-zero default, which would move every seed-42 figure and every calibration in this project for a screening convenience alone. Sweeping it directly answers the planning question this parameter exists for without either cost. The parameter is nonetheless included in the screened set, at a lower bound of zero, so that every other parameter's elementary effects are taken across configurations with the threshold in force as well as disabled; its own rank is accordingly a measurement of the on/off transition this paragraph describes, and is annotated as such wherever it is reported. `docs/Planning_Implications.md`'s third recommendation records the finding against the planning recommendation it supports.

### Transport Fleet-Size Sweep

<!-- SWEEP days=360 -->
<!-- SWEEP seed=42 -->
<!-- SWEEP window_days=90 -->
<!-- SWEEP transport_replications=30 -->
<!-- SWEEP pmvamb=1,2,3,4,5 -->
<!-- SWEEP hx240m=1,2,3,4 -->

30 replications of 360 simulated days per sweep point at control seed 42, with one override per point: the PMV Ambulance fleet swept across 1 to 5 vehicles and the HX2 40M fleet across 1 to 4, each with the other fleet held at its shipped establishment size, on the sustained-operations protocol. The design runs twice, once under the shipped default configuration and once under the `high_intensity` scenario profile, to establish whether the margin the first reports survives at the higher casualty rate.

`plot_transport_capacity_margin_by_fleet_size()` (`R/analysis_sweeps.R`) resolves the named scenario against the parsed `env_data.json` (`resolve_scenario()`, `R/scenario.R`) before applying the per-point fleet-size override, rebuilds the environment via `build_environment()`, and runs the same replication engine the comparative scenario runner uses. Run via:

```
Rscript scripts/run_transport_sweep.R --refresh-baseline
Rscript scripts/run_transport_sweep.R --scenario high_intensity --refresh-baseline
```

The flag is the only way to write this sweep's copy of the tracked `data/sweeps/`, and it runs the protocol above rather than whatever arguments accompany it beyond `--scenario`. `data/sweeps/transport_capacity_by_fleet_size.csv` holds the shipped configuration's full per-point results, and `data/sweeps/transport_capacity_by_fleet_size_high_intensity.csv` the `high_intensity` re-run's, each including the interval bounds omitted from the companion paper's tables.

The horizon, replication count and control seed above are shared with the forward holding frontier and the R2B holding threshold sweep, so that a reader comparing the three tables is comparing one horizon rather than three; this design states them and the other two do not repeat them.

### National Support Base Demand and the Airlift Schedule

<!-- AIRLIFT days=360 -->
<!-- AIRLIFT replications=30 -->
<!-- AIRLIFT failure_probabilities=0,0.05,0.10,0.15,0.25,0.40 -->
<!-- AIRLIFT sortie_intervals=3,5,7,10,14 -->

30 replications of a 360-day campaign at control seed 42 in each of thirteen configurations: the shipped configuration under each casualty intensity, six values of `role4.ame.failure_probability` from 0 to 0.40, and five values of `role4.ame.schedule_interval_days` from 3 to 14. The seed is set once before each configuration, so replication $i$ of every arm draws the same per-replication seed. Invoked as:

```
Rscript scripts/run_airlift_sweep.R --refresh-baseline
```

`tests/checks/check_airlift_protocol.R` asserts that the parameters above are the ones the code holds, that the tracked responses carry that replication count across the thirteen configurations, and that every figure the companion paper's three tables print is the tracked summary's own, a missing table, row or column failing rather than passing quietly.

This is a different experiment from [Strategic Airlift Reliability Sweep](#strategic-airlift-reliability-sweep) below, which asks at a 360-day horizon whether a campaign collapses and reports a probability. This one asks what the schedule costs within the campaign the rest of the companion paper measures, and reports means with intervals. Each replication is reduced to one row of responses inside the forked worker that produced it, as the sustained-operations protocol reduces to a daily series, so thirteen configurations at fifty replications hold the responses rather than the monitoring data behind them. The tracked evidence set is `data/airlift/`.

Two properties of the measurement needed establishing before any of it could be reported.

**The Role 4 peak is drawn under the replication's own seed.** Each evacuated casualty's length of stay at the national support base is drawn by the analysis rather than by the simulation (`README.md`'s Further Development L30), so the census and the peak taken from it otherwise depend on how many draws preceded them in the session rather than on the campaign alone: the same finished campaign gives a peak of 117, 119 or 121 from three different stream positions. Drawing it under the replication's seed makes every response a function of that seed, which is what an interval across replications requires, and the caller's stream is restored so the measurement stays stream-neutral.

**A sortie scheduled at exactly the horizon is censored, not cancelled.** A sortie's outcome is reconstructed from the capacity it adds and the seats taken afterwards, and one scheduled at the instant the run ends never resolves. Counting it as a cancellation reported rates of 10%, 17% and 33% at a configured probability of zero in the sortie interval sweep, purely because 30 divides by 3, 5 and 10; the intervals that do not divide it correctly reported zero. Such a sortie is now dropped from both the scheduled and the flown count, after which the whole interval sweep reports zero and the reliability sweep tracks its configured values, measuring 6%, 10%, 17%, 25% and 41% against a configured 5%, 10%, 15%, 25% and 40%.

**The split of R2E holding occupancy is measured rather than inferred.** One pool of holding beds carries four unrelated stays: the wait for a sortie, in-theatre recovery, the post-definitive holding fallback and the post-operative damage control hold. Each is reconstructed from what the model recorded, and none is taken as the remainder of the others, so the four can disagree with the pool the resource monitor measured and the difference is reported rather than absorbed. Both airlift routes stage in a holding bed, a ventilated casualty on the critical route reaching one only on step-down from its pre-flight intensive care, so the route decides how much of a wait consumes the pool rather than whether it does.

Each stay is bounded by the attribute its own exit route sets, which is what makes the reconstruction exact. A casualty who dies while awaiting a sortie releases its staging bed and never departs, so bounding that stay by the departure charged it with the whole unserved remainder of the campaign; that was the residual a minority of campaigns carried, and it is why the error was always an over-count. `tests/checks/check_holding_occupancy_split.R` defends the result: that the four stays account for the measured pool exactly at the shipped configuration, under a cancellation rate that forms a backlog and under one that leaves casualties staged at the close; that they do so in every one of the tracked replications; that the evacuation component agrees with a casualty-by-casualty recount taken independently of the function under test; that a wait still running when the window closes is charged to the window's end rather than dropped; and that a casualty who died in a staging bed is charged to its death, asserted against the superseded estimator that charged it to the close.

### Strategic Airlift Reliability Sweep

<!-- COLLAPSE days=360 -->
<!-- COLLAPSE replications=30 -->
<!-- COLLAPSE window_days=90 -->
<!-- COLLAPSE probabilities=0,0.05,0.1,0.15,0.2,0.25 -->
30 replications of 360 simulated days per arm at control seed 42, under the shipped default configuration with one override per arm: `role4.ame.failure_probability` at 0, 0.05, 0.10, 0.15, 0.20 and 0.25. The six arms draw from one seed vector, so replication $k$ of every arm runs the same parent stream and the arms are paired.

This is the longest experiment in the project, at 180 replication-years, and it is long by necessity rather than by preference. The response is a state a campaign reaches and does not leave, and the horizon has to exceed the time that state takes to develop: the effect is invisible at 30 days and only partly formed at 180. Sizing was governed by the replication count rather than the horizon, the quantity of interest being a probability rather than a mean, which needs roughly 217 replications for a half-width of five percentage points and the 30 replications run return the wide intervals the companion paper's table carries.

The response is not the mean of anything. Each airlift route is classified separately, the critical-care and standard seat pools filling independently, and a route is classified collapsed in a campaign where the backlog of casualties awaiting a place on it is still rising over the late half of the campaign, by the late-half rule of [Classifying Stability](#classifying-stability) applied to the replication's own block means, and where that backlog's late-half mean also exceeds the places one sortie of the configured airframe opens on the route; the reported quantity is the share of replications in which each route collapses. Neither condition suffices alone. A level threshold cannot tell a collapse from the ordinary wait between weekly sorties, because the closing backlog of a campaign that keeps up is spread continuously from a few casualties to tens and offers no gap a threshold could sit in. A trend test alone flags a negligible slope on a small backlog, the drift rule being a fraction of the backlog's own level, and so classified the standard route, a third used and never holding more than a few casualties, as collapsed in two campaigns of thirty; a backlog the next sortie would clear in full has not outrun the airlift. The route's utilisation, its demand over the campaign divided by the places its flown sorties opened, is reported beside the classification as the quantity whose reaching one makes a queue unable to settle.

Invoked as:

```
Rscript scripts/run_airlift_collapse.R --refresh-baseline
```

Each replication is reduced to a daily series inside the forked worker that produced it and the series alone is returned, since holding thirty 360-day monitoring sets in memory is what would otherwise bound the experiment. The two capabilities the design needs exist separately in the other entry points, `scripts/run_long_horizon.R` running a reducing 360-day replicated campaign and `scripts/run_airlift_sweep.R` sweeping `role4.ame.failure_probability` at a 30-day horizon; this command is the two together with the collapse classification, which neither of them reports. `tests/checks/check_airlift_collapse_protocol.R` asserts that the parameters above are the ones the code holds, that the classifier averages each replication over the closing window's days at an inclusive threshold rather than reading the window's worst day, and that the tracked summary is the table the companion paper prints.

### Role 4 Bed Demand

<!-- ROLE4DEMAND days=360 -->
<!-- ROLE4DEMAND replications=30 -->
<!-- ROLE4DEMAND window_days=90 -->
<!-- ROLE4DEMAND seed=42 -->
<!-- ROLE4DEMAND scenarios=moderate_intensity,high_intensity -->
<!-- ROLE4DEMAND failure_probabilities=0,0.05,0.10,0.15,0.25,0.40 -->

30 replications of a 360-day campaign at control seed 42 under each casualty intensity, and the same count under the moderate profile at each of six values of `role4.ame.failure_probability` from 0 to 0.40. The seed is set once before each configuration, so replication $i$ of every configuration draws the per-replication seed the strategic airlift measurement drew for it. Invoked as:

```
Rscript scripts/run_role4_demand.R --refresh-baseline
```

The national support base is given no capacity, queue or shortfall, so what is reduced is the demand a campaign places on it. Each replication is reduced inside the forked worker that produced it to a daily census of the casualties in a Role 4 bed, divided by ward phase (intensive care, and the holding beds that follow it or receive a casualty directly) and by origin (battle injury, disease and non-battle injury, and the reconstruction cohort, which takes precedence over injury type because the reconstruction sequence sets the length of its intensive care phase), together with the operations owed that day, divided by source (the definitive repair a casualty carries rearward, the debridements and the reconstruction that ends a reconstruction sequence), and the theatre minutes owed. The three divisions are counted from one expansion of each stay into bed-days, so the wards sum to the total and so do the origins, and a stay running past the horizon is counted to the horizon and no further. The length of stay is drawn under the replication's own seed, as in [National Support Base Demand and the Airlift Schedule](#national-support-base-demand-and-the-airlift-schedule), and the census and the operations owed rest on one draw, so the census total is the Role 4 peak that section reports and the operations owed are those the policy sweep reports.

The operations owed are rebuilt from the two draws `compute_role4_surgical_demand()` takes, in the same order, so they are that function's own operations carrying the source it discards, and a source split that did not sum to its total would fail the check below. The reconstruction sequence of a casualty admitted late runs past the last day, so those operations are counted apart rather than clamped into the final day or dropped, which makes the total the one the policy sweep reports. The figure of operations over time averages each whole week, the interval between scheduled sorties, and drops a trailing partial week rather than weighting it by fewer days. Three responses are taken from each daily series: its mean over the whole campaign, its peak, and its mean over the closing 90 days, the window the other sustained-horizon responses use. The mean includes the opening days, in which the census is still filling, because a planner commits beds against the whole campaign, and the closing-window mean is the figure that reads as sustained once the opening has passed. The interval is the Student $t$ interval about the mean of the replications. Whether demand has settled is read on the sustained-operations convention of [The Protocol](#the-protocol): the 30-day block means of the census are classified by their late slope, and the cumulative moving average of the mean total census is read at four days, the census being a function of cumulative evacuations rather than of a pool's occupancy and so not assumed to settle. The response of demand to the evacuation policy, the R2E holding establishment and the saturation release is read from those sweeps' own evidence sets, which already carry the peak, the closing-window mean and the operations owed; the cancellation response is measured here, the airlift sweep's evidence set carrying the peak alone, and at a horizon, a seed and a configuration that make its peak the airlift reliability arm's own.

The load left when the campaign ends is measured twice. The first follows each stay running on the last day to the end of the length of stay already drawn for it, without clipping it to the campaign window. The second also flies out the casualties still awaiting airlift on the last day, on the sorties the schedule would have flown next at the configured interval and places, each route boarding in queue order, a casualty dying in place of boarding where the death time drawn when they were staged comes first; those flown out are admitted with lengths of stay drawn as for any other. Each is taken under the replication's own seed from its own position, so the first is unchanged by the second. Casualties whose evacuation was not yet decided on the last day are in neither.

`tests/checks/check_role4_demand_protocol.R` asserts that the parameters above are the ones the code holds, that the tracked evidence carries that replication count and horizon at both intensities and every probability, that the responses, the summary and the daily mean are each the reduction of the series beside them, that the wards and the origins each sum to the total on every day and the three sources sum to the operations owed, that the census peak equals the peak the strategic airlift, reliability and policy evidence sets report under the same seed, and that every figure the results section prints is the tracked summary's own. The reductions are asserted against hand-computed inputs, so a table agreeing with the summary is not two copies of one error. The tracked evidence set is `data/role4_demand/`.

### Evacuation Policy Sweep

<!-- POLICY days=360 -->
<!-- POLICY replications=30 -->
<!-- POLICY window_days=90 -->
<!-- POLICY policies=15,21,30,45,60 -->
Thirty replications of 360 simulated days at each of five evacuation policies, at control seed 42 under the shipped default configuration with one override per arm: `r2eheavy.recovery.evacuation_policy_days` at 15, 21, 30, 45 and 60. The range is the one the doctrinal source states, which names 30 days as a worked example and is explicit that the threshold is a command decision spanning at least 15 to 60 days; the shipped 21 and the previously shipped 30 both appear in it, so the sweep contains both published configurations rather than a window around one of them. Invoked as:

```
Rscript scripts/run_policy_sweep.R --refresh-baseline
```

One control seed is set per arm, so replication $k$ of every arm runs the same parent stream and the arms are paired. Differences between policies are taken within replication rather than between arm means. The arms do not share a casualty stream, a policy changing when each casualty leaves a bed and so every draw after it, and their responses are uncorrelated within replication ([Pairing Arms on a Control Seed](#pairing-arms-on-a-control-seed)), so the paired interval is valid but no narrower than an unpaired one.

The horizon is 360 days because the response the sweep exists to measure is a state the forward pools reach rather than a rate they run at, and it takes months to develop: the effect is invisible over a 30-day campaign, in which a retained casualty's convalescence has barely begun. Forward stability is accordingly measured over the campaign's closing 90 days rather than over the whole of it, an average over the whole horizon mixing a settled system with one still filling. Returns to duty, died of wounds, evacuation decisions and the national support base census are campaign totals or closing-window states rather than series, which is why the sweep reduces its own responses rather than extending the sustained-operations daily series.

Two responses are computed by the analysis pipeline as well, and the sweep must agree with it rather than merely compute something of the same name. Returns to duty and the realised in-theatre share are both compared against external anchors, the second against the 7.6% to 42.1% historical envelope, so a sweep using its own definition would be comparing the wrong quantity to the envelope. `tests/checks/check_policy_sweep_protocol.R` asserts the agreement on one run's monitors, along with the closing-window estimator on a constructed monitor whose answer is computable by hand, that the in-theatre share responds to the policy each arm ran under rather than to the configuration global, and that the tracked summary is the table the companion paper prints.

### R2E Holding Establishment Sweep

<!-- ESTABLISHMENT days=360 -->
<!-- ESTABLISHMENT replications=30 -->
<!-- ESTABLISHMENT beds=30,45,60,90 -->
Thirty replications of 360 simulated days at each of four R2E holding establishments, at control seed 42 under the shipped default configuration and the shipped 21-day evacuation policy, with `elms.r2eheavy.beds.hold.qty` set to 30, 45, 60 and 90. 30 is the shipped establishment. Invoked as:

```
Rscript scripts/run_policy_sweep.R --refresh-baseline --policies 21 --hold-beds 30,45,60,90
```

The establishment is swept because it and the evacuation policy are substitutes: both free forward capacity, the first by holding more casualties and the second by retaining fewer, and a planner choosing between them needs their relative cost rather than either alone. The policy sweep above holds the establishment at its shipped value throughout, so it can say that a 21-day policy is stable at 30 beds and cannot say whether a longer policy would be stable at a larger pool, which is the question a force structure review asks.

The two axes enter the configuration at different points, and the distinction is load-bearing rather than incidental. The policy is a variable and is set after `build_environment()`, which is what gives the parsed name-and-value pairs their names; the establishment is a bed count in `elms`, from which `build_environment()` constructs the resources themselves, so it is set before that call. Setting either on the wrong side of it writes a value nothing reads, which is a failure that produces a plausible flat result rather than an error. `set_hold_establishment()` accordingly fails where the element or its pool cannot be found rather than returning the configuration unchanged, and `tests/checks/check_policy_sweep_protocol.R` asserts that each swept establishment builds that many resources, at counts deliberately not multiples of the shipped 30 so that an off-by-a-factor error is visible as well as an ignored argument.

The arms are paired on one control seed, as the policy sweep's are, so a difference between two establishments is measured within replication. The establishment sweep writes its own `establishment_sweep*` files rather than adding rows to the policy sweep's, that sweep being a published result with a regression check reading it; one file carrying both experiments would leave the check unable to tell which rows it was asserting. The tracked evidence set is `data/policy/`.

### High-Intensity Policy by Establishment Grid

<!-- HIGHGRID scenario=high_intensity -->
<!-- HIGHGRID baseline=21d_30b -->
Thirty replications of 360 simulated days at each of the twenty cells of the cross product of the five evacuation policies and the four R2E holding establishments above, at control seed 42 under the `high_intensity` profile. The profile is applied through `resolve_scenario()` before either override, and every file the run writes carries `_high_intensity` before its extension (`scenario_output_suffix()` in `R/scenario.R`), checkpoints included, so the run cannot overwrite the default evidence set. Invoked as:

```
Rscript scripts/run_policy_sweep.R --scenario high_intensity --refresh-baseline --policies 15,21,30,45,60 --hold-beds 30,45,60,90
```

The two levers are crossed rather than swept separately because the question under the high-intensity profile is which combination holds the R2E pools, and the default sweeps cannot answer it: no R2E pool saturates there until the policy reaches 30 days, and the holding queue is near zero at the shipped establishment. Each cell is paired on one control seed, as the sweeps above are, and the paired difference of each cell is taken against the shipped 21-day policy at 30 beds within replication. Pairing on the policy alone would merge the four establishments of a policy into four differences per replication, so the cell is the unit of pairing and the script labels each by policy and beds (`21d_30b`). Each replication records whether the R2E holding queue, the post-operative overflow census and the staging overflow census are still rising over the late half of the campaign, with each one's late-half slope (`policy_pool_trends()`, `R/policy_sweep.R`). The results paper counts the replications in which each pool is not growing, and classifies the cell as a whole: a pool is growing across the cell where the mean of its replications' slopes is positive with a 95% interval excluding zero and a drift of at least one percent of its level per block, the rule `classify_stability()` applies to block means across replications, and the cell holds where no pool is growing. The cell is judged as a whole rather than by requiring every replication to pass, a single campaign's fit flagging growth by chance in a few replications of thirty. The tracked evidence set is `data/policy/`, in the `establishment_sweep_high_intensity*` files.

### Moderate-Intensity Policy by Establishment Grid

<!-- MODGRID policies=21,24,27,30 -->
<!-- MODGRID hold_beds=30,45,60 -->
<!-- MODGRID baseline=21d_30b -->
<!-- MODGRID replications=30 -->
<!-- MODGRID days=360 -->
<!-- MODGRID output_tag=moderate_grid -->
Thirty replications of 360 simulated days at each of the twelve cells of the cross product of four evacuation policies and three R2E holding establishments, at control seed 42 under the shipped default configuration. The evacuation policy sweep measured 21 and 30 days at moderate intensity and found the R2E holding pool under half occupied at the first and saturated at the second, and nothing between them; this grid measures 24 and 27 days beside them, at the shipped 30 holding beds and at 45 and 60. Invoked as:

```
Rscript scripts/run_policy_sweep.R --policies 21,24,27,30 --hold-beds 30,45,60 --output-tag moderate_grid --refresh-baseline
```

The run uses the arrangement of the high-intensity grid above: each cell is one arm paired on one control seed, the paired difference of each cell is taken against the shipped 21-day policy at 30 beds within replication, and the stability counts and cell verdicts are the high-intensity grid's. Its arm checkpoints are shared with the establishment sweep, since an arm at a given policy and establishment is one measurement whichever grid asks for it, so the three cells at 21 days are read back from the establishment sweep and the nine others are new. The `--output-tag` option gives the summary, replication and paired files their own stem (`establishment_sweep_moderate_grid`), which keeps the grid from overwriting the establishment sweep that a published table and a regression check read. The largest policy that holds the R2E pools at an establishment is the greatest swept policy at which the cell holds, and the gain per added bed divides the paired gain in returns to duty at that cell by the beds added beyond the shipped 30. The tracked evidence set is `data/policy/`, in the `establishment_sweep_moderate_grid*` files.

### High-Intensity Sortie Interval by Policy and Establishment Grid

<!-- INTGRID intervals=3,5,7 -->
<!-- INTGRID policies=21,30 -->
<!-- INTGRID hold_beds=30,60 -->
<!-- INTGRID baseline=7s_21d_30b -->
<!-- INTGRID replications=30 -->
<!-- INTGRID days=360 -->
Thirty replications of 360 simulated days at each of the twelve cells of the cross product of three intervals between strategic sorties, two evacuation policies and two R2E holding establishments, at control seed 42 under the `high_intensity` profile. The grid of the evacuation policy and the establishment held the airlift at its shipped seven-day interval and found no cell that kept the R2E pools below the threshold; the interval sweep of the strategic airlift section varied the interval alone. This grid measures the three jointly. Invoked as:

```
Rscript scripts/run_policy_sweep.R --scenario high_intensity --policies 21,30 --hold-beds 30,60 --sortie-intervals 3,5,7 --refresh-baseline
```

The run uses the arrangement of the grids above: each cell is one arm paired on one control seed, and the paired difference of each cell is taken against the shipped cell, the seven-day interval with the 21-day policy at 30 beds, within replication. The `--sortie-intervals` option sets `role4.ame.schedule_interval_days` after the environment is built, as the airlift sweep does, and gives the grid its own `interval_sweep_high_intensity*` files and arm checkpoints, each arm carrying the interval it ran at; the seven-day cells are measured again rather than read from the establishment grid, so that every cell of this grid was reduced by one response set. The reduction adds the mean wait of the casualties who boarded on the critical and on the standard airlift channel (`ame_route`) and the casualties of each channel decided for evacuation who were still waiting at the close, having neither boarded, died while waiting nor returned to duty, so a residual wait is attributed to the channel that carries it. The stability count is the replications whose closing 90-day mean queue is below twenty casualties in both R2E pools. The tracked evidence set is `data/policy/`, in the `interval_sweep_high_intensity*` files.

### High-Intensity Replications of the Lever Experiments

<!-- HIGHINT scenario=high_intensity -->
<!-- HIGHINT replications=30 -->
<!-- HIGHINT days=360 -->
Nine further experiments are repeated under the `high_intensity` profile at the protocol each already documents: the strategic airlift sortie interval and reliability sweeps, the forward holding frontier, the R2B pre-open hold window, the post-operative intensive care gate, the casualty surge stress test, the forward surgical saturation release sweep, the joint R2B holding capacity and evacuation threshold sweep, the casualty surge event size sweep and the strategic airlift collapse classification. Each is invoked as its default experiment is, with `--scenario high_intensity` added, and `--refresh-baseline` still fixes the replications, horizon and seed rather than accepting the caller's:

```
Rscript scripts/run_hold_window.R --scenario high_intensity --refresh-baseline
Rscript scripts/run_icu_gate.R --scenario high_intensity --refresh-baseline
Rscript scripts/run_casualty_surge.R --scenario high_intensity --refresh-baseline
Rscript scripts/run_saturation_sweep.R --scenario high_intensity --refresh-baseline
Rscript scripts/run_hold_threshold_sweep.R --scenario high_intensity --refresh-baseline
Rscript scripts/run_casualty_surge_size_sweep.R --scenario high_intensity --refresh-baseline
Rscript scripts/run_airlift_collapse.R --scenario high_intensity --refresh-baseline
Rscript scripts/run_airlift_sweep.R --scenario high_intensity --refresh-baseline
Rscript scripts/run_forward_hold_sweep.R --scenario high_intensity --refresh-baseline
```

The profile is applied through `resolve_scenario()` before the experiment's own override, so the lever is varied around the high-intensity configuration rather than the default. Every file an experiment writes, its arm and grid-point checkpoints included, carries `_high_intensity` before its extension (`scenario_output_path()` in `R/scenario.R`), so a run under the profile cannot overwrite the default evidence set and the two sets sit side by side under one directory. The experiments with arms or grid points checkpoint each as it completes and resume from the checkpoint, named for its replications and days so that a checkpoint from another protocol is never reused, and kept under the untracked `outputs/checkpoints/` so that the tracked evidence holds measurements alone and a checkout of a changed model measures every arm afresh; a sweep of fifteen 360-day grid points would otherwise lose every point to one interruption. The illustrative single run behind the casualty surge timeline is written for the default profile only, since the image it produces is tracked under one name. The strategic airlift sortie interval and reliability sweeps (`scripts/run_airlift_sweep.R`) are not repeated, that experiment fixing its own scenarios arm by arm, and the forward intensive care holding sweep is not repeated, its script not yet taking a scenario.

The airlift sweeps under the profile run the interval and reliability arms alone, writing `airlift_replications_high_intensity.csv` and `airlift_summary_high_intensity.csv`, because the default files already hold the baseline of both intensities; each swept value is checkpointed as it completes. The forward holding frontier runs its seven arms of the default protocol under the profile.

### Forward Surgical Saturation Release Sweep

Thirty replications of 360 simulated days at each of nine saturation thresholds, at control seed 42 under the shipped default configuration with one override per arm: `r2eheavy.second_surgery.saturation_queue_threshold` at 0, 1, 2, 3, 5, 8, 12, 16 and 24 queued casualties. Zero disables the release and is the arm every other is measured against. Invoked as:

```
Rscript scripts/run_saturation_sweep.R --refresh-baseline
```

The sweep exists because the threshold had no source to set it from. No open-access source reports the surgical backlog at which a deployed hospital begins evacuating casualties between the abbreviated operation and the definitive repair, so the shipped value is an informed estimate under this project's source prioritisation, and the sweep is what that estimate is derived from rather than a check on a value chosen elsewhere. The shipped 8 is the mean closing-window theatre queue an unrelieved campaign carries, which anchors it on a measured property of the model rather than on whichever arm reads best among the responses the sweep itself reports; selecting the threshold on those responses would be choosing the answer from the same data used to measure it.

The response set is the policy sweep's, extended with four the trade needs and neither sweep previously carried: the forward theatre queue, the casualties released with the repair outstanding, and the operations and theatre-minutes owed at the national support base. The theatre queue is measured over both stages of the two-stage seizure, an operating theatre bed and then a surgical section, because a casualty waiting to be operated on is blocked on exactly one of them and counting either alone counts half the backlog; that is also what `r2e_theatre_queue()` reads live inside the model, so the swept response and the decision the sweep varies measure the same quantity. The arms are paired on one control seed as the policy sweep's are, each arm is checkpointed as it completes, and the sweep writes its own `saturation_sweep*` files. The tracked evidence set is `data/policy/`.

The range runs past the point at which a higher threshold might stop firing, so that an inert value is identified by measurement rather than assumed. Whether a threshold fires depends on the horizon and the casualty load, because the release is a saturation response to a queue that grows with both; the companion paper reports where the swept thresholds fire. `tests/checks/check_definitive_repair_release.R` asserts that the release is reachable at a threshold in force and absent at zero.

### Surgical Team Establishment Sweep

<!-- SURGICAL_TEAMS replications=30 -->
<!-- SURGICAL_TEAMS days=360 -->
<!-- SURGICAL_TEAMS seed=42 -->
<!-- SURGICAL_TEAMS window_days=90 -->
<!-- SURGICAL_TEAMS baseline=R2E 3, R2B 1 -->
<!-- SURGICAL_TEAMS arms=R2E 3, R2B 1;R2E 4, R2B 1;R2E 6, R2B 1;R2E 3, R2B 2;R2E 4, R2B 2 -->
Thirty replications of 360 simulated days at each of five surgical establishments, at control seed 42, under the shipped default configuration and again under the `high_intensity` profile. An arm is a count of surgical sections per echelon: R2E at 3 (shipped), 4 and 6 sections, and R2B at 1 (shipped) or 2 per unit, with the last arm applying 4 at R2E and 2 at R2B together. R2E fields two operating theatres in every arm, so four sections puts two on each shift and staffs both theatres around the clock, while six adds a third pair of sections for which there is no theatre. The counts enter through `elms.r2eheavy.sub_elms.surg.qty` and `elms.r2b.sub_elms.surg.qty` and are set on the resolved configuration before `build_environment()` constructs the resources from them, `set_surgical_sections()` failing where the element cannot be found rather than returning the configuration unchanged. Invoked as:

```
Rscript scripts/run_surgical_team_sweep.R --refresh-baseline
Rscript scripts/run_surgical_team_sweep.R --scenario high_intensity --refresh-baseline
```

The sweep tests the first recommendation of the planning paper, which until it ran rested on an argument from the model's structure. Two properties of the roster make the arms interpretable, and `tests/checks/check_surgical_roster.R` asserts both. Every member of a section carries one shift, so a section is staffed or not and never half of each; and sections alternate between the two shifts in the order they are built, so a fourth R2E section makes two on each shift and a second R2B section takes the shift the first does not. A unit that fields more than one section gives each casualty the first section on shift to come free, and only then a theatre (`seize_first_free_section()` in `R/trajectories_common.R`); the choice consumes no random number, and a unit fielding one section takes it directly, which is why the shipped arm reproduces the tracked seed-42 campaign byte for byte.

Each replication is reduced inside the forked worker to one row of responses and a daily series of the R2E theatre queue and occupancy. The counts of diversions from R2B (for a closed section and for a busy theatre), operations performed at each echelon and deferrals at the intensive care gate are those the hold window reduction reports; the theatre queue is the two-stage backlog of the saturation sweep, measured over the closing 90 days, and the remaining responses are the casualties released with the repair outstanding, deaths of wounds, returns to duty and the share of post-definitive care served in an intensive care bed. The daily series is what allows the verdict that matters for the establishment: it is averaged into 30-day blocks and classified by the late-half fit of [Classifying Stability](#classifying-stability), so that an arm is reported as converged or drifting and, where it drifts, by the shortfall per day that remains. The arms are paired on one control seed each, as the establishment sweeps are, and each arm is checkpointed as it completes. Changing an establishment alters the draws a replication takes, so the arms do not share a casualty stream and the pairing removes only the variance the shared parent seed carries. The tracked evidence set is `data/surgical_teams/`.

### R2E Intensive Care Bed Establishment Sweep

<!-- ICU_BEDS replications=30 -->
<!-- ICU_BEDS days=360 -->
<!-- ICU_BEDS seed=42 -->
<!-- ICU_BEDS window_days=90 -->
<!-- ICU_BEDS baseline=4 beds -->
<!-- ICU_BEDS beds=4;6;8;12;16 -->
Thirty replications of 360 simulated days at each of five R2E intensive care bed establishments, at control seed 42, under the shipped default configuration and again under the `high_intensity` profile. The arms are 4 (shipped), 6, 8, 12 and 16 beds, the last four times the shipped establishment so that the smallest establishment at which the pool converges is either found or reported as beyond the range. The count enters through `elms.r2eheavy.beds.icu.qty` and is set on the resolved configuration before `build_environment()` constructs the resources from it, `set_icu_establishment()` failing where the pool cannot be found rather than returning the configuration unchanged. R2B intensive care beds are not swept. Invoked as:

```
Rscript scripts/run_icu_bed_sweep.R --refresh-baseline
Rscript scripts/run_icu_bed_sweep.R --scenario high_intensity --refresh-baseline
```

An intensive care stay at R2E seizes the bed alone. The R2E intensive care sections (an intensivist and four nurses each, three of them) are built as resources, but the stabilisation, post-operative and pre-flight stays take no member of a section, so staff do not constrain the pool and sweeping beds alone measures what the model represents. That is a property the design depends on and `tests/checks/check_icu_bed_sweep_protocol.R` asserts it as an absence, so a later change that makes a stay seize staff fails the check and sends the design back for revision. The ratio of nurses to beds each arm would imply at the shipped three sections is reported beside the results as a cost the model does not charge.

Each replication is reduced inside the forked worker to one row of responses and a daily series of the R2E intensive care and holding queues and occupancy. The scalar responses are those of the policy sweep (`reduce_policy_replication()`), so the occupancies, queues, returns to duty, deaths of wounds, post-definitive intensive care access and Role 4 census are the quantities that sweep reports; the share of post-operative care taken in a holding bed, the deferrals at the theatre gate and the mean strategic evacuation wait of the critical route are added. The daily series is averaged into 30-day blocks and classified by the late-half fit of [Classifying Stability](#classifying-stability), so each pool is reported as converged or drifting and, where it drifts, by the shortfall per day that remains. The arms are paired on one control seed each, as the other establishment sweeps are, and changing the establishment alters the draws a replication takes, so the arms do not share a casualty stream and the pairing removes only the variance the shared parent seed carries. Each arm is checkpointed as it completes, and each finished replication is saved as it completes under `outputs/checkpoints/` (untracked), so an interrupted run resumes at the replication in flight; the seeds are fixed by the control seed, so the resumed result equals an uninterrupted one. The tracked evidence set is `data/icu_beds/`.

### R2E Operating Theatre Establishment Sweep

<!-- OT_BEDS replications=30 -->
<!-- OT_BEDS days=360 -->
<!-- OT_BEDS seed=42 -->
<!-- OT_BEDS window_days=90 -->
<!-- OT_BEDS baseline=2 theatres, 3 sections -->
<!-- OT_BEDS arms=2/3;3/3;2/6;3/6;4/8 -->
Thirty replications of 360 simulated days at each of five R2E operating theatre and surgical section establishments, at control seed 42, under the shipped default configuration and again under the `high_intensity` profile. What limits a theatre is the number of sections on shift at once against the number of theatres, not the section count itself: odd-numbered sections take the first shift and even-numbered the second, so three sections put two on the larger shift, six put three on each and eight four. A section still operating when its shift ends keeps its theatre until it finishes, so at a shift change an incoming section can find every theatre held by an overrunning operation. The arms are chosen on that ratio: two theatres and three sections (shipped, two on shift against two theatres), three theatres and three sections (two on shift against three theatres, the third used only when operations overrun a shift change), two theatres and six sections (three on shift against two), three theatres and six sections (the third theatre isolated) and four theatres and eight sections (balanced growth). The theatre count enters through `elms.r2eheavy.beds.ot.qty` and the section count through `elms.r2eheavy.sub_elms.surg.qty`, both set on the resolved configuration before `build_environment()` constructs the resources, `set_ot_establishment()` failing where the theatre pool cannot be found rather than returning the configuration unchanged. R2B theatres are not swept, a unit's one or two sections never being on shift together. Invoked as:

```
Rscript scripts/run_ot_bed_sweep.R --refresh-baseline
Rscript scripts/run_ot_bed_sweep.R --scenario high_intensity --refresh-baseline
```

A theatre is a room: its staff come from the surgical section, which the casualty takes before it takes a theatre, so the theatre count reaches the model through the capacity of the unit's theatre pool alone, which `tests/checks/check_ot_bed_sweep_protocol.R` asserts. Each replication is reduced inside the forked worker to the surgical team sweep's responses (`reduce_surgical_replication()`), the theatre, intensive care and holding occupancy and queue over the closing window, and a daily series of the theatres, intensive care, holding and the two R2E overflow points, faster surgery moving load onto the beds behind the theatre. Each pool's daily series is classified by the late-half fit of [Classifying Stability](#classifying-stability). Every arm is compared with the shipped establishment, and the third theatre at six sections with two theatres at six sections, the comparison that isolates a theatre where the theatres limit; Holm's adjustment is taken over every row of the experiment's paired file. The arms are paired on one control seed each and do not share a casualty stream. The shipped arm and the six-section arm at two theatres are the surgical team sweep's configurations under the same seed, and the protocol check asserts that they reproduce its tracked replications in every response the two share. Each finished replication is saved as it completes under `outputs/checkpoints/` (untracked), so an interrupted run resumes at the replication in flight. The tracked evidence set is `data/ot_beds/`.

### Surgery and Post-Operative Bed Sweep

<!-- POST_OP replications=30 -->
<!-- POST_OP days=360 -->
<!-- POST_OP seed=42 -->
<!-- POST_OP window_days=90 -->
<!-- POST_OP scenario=high_intensity -->
<!-- POST_OP baseline=3 sections, 2 theatres, 4 ICU, 30 hold -->
<!-- POST_OP arms=3/2/4/30;6/3/4/30;6/3/4/60;6/3/4/90;6/3/8/30;6/3/8/60;6/3/8/90;6/3/12/30;6/3/12/60;6/3/12/90 -->
Thirty replications of 360 simulated days at each of ten R2E establishments, at control seed 42, under the `high_intensity` profile alone, where the [operating theatre sweep](#r2e-operating-theatre-establishment-sweep) shows added surgery moving load onto the beds behind the theatre. Surgery is held at six surgical sections and three theatres, the arm of that sweep that relieves the theatre queue without the idle rooms of four, and crossed with four, eight and twelve R2E intensive care beds and 30, 60 and 90 holding beds; the shipped establishment of three sections, two theatres, four intensive care beds and 30 holding beds is the tenth arm. The four counts enter through `elms.r2eheavy.beds.ot.qty`, `elms.r2eheavy.sub_elms.surg.qty`, `elms.r2eheavy.beds.icu.qty` and `elms.r2eheavy.beds.hold.qty`, each set on the resolved configuration before `build_environment()` by the setter of the sweep that owns it, every one failing rather than returning the configuration unchanged. Invoked as:

```
Rscript scripts/run_post_op_capacity_sweep.R --refresh-baseline
```

Each replication is reduced inside the forked worker by the operating theatre sweep's reduction (`reduce_ot_bed_replication()`), so its responses and daily pool series are that sweep's, and each pool is classified by the late-half fit of [Classifying Stability](#classifying-stability). Every arm is compared with the shipped establishment, and every arm with added beds with the added surgery at the shipped beds, the comparison that isolates what the beds buy once the surgery is in place; Holm's adjustment is taken over every row of the experiment's paired file. The arms are paired on one control seed each and do not share a casualty stream. The shipped arm and the added surgery at the shipped beds are the operating theatre sweep's shipped and three-theatre, six-section configurations under the same seed, and `tests/checks/check_post_op_capacity_protocol.R` asserts that they reproduce its tracked high-intensity replications in every response the two share, and that each count set is the capacity of the pool the model builds. Each finished replication is saved as it completes under `outputs/checkpoints/` (untracked). The tracked evidence set is `data/post_op_capacity/`.

### R2B Second Theatre Sweep

<!-- R2B_THEATRE replications=30 -->
<!-- R2B_THEATRE days=360 -->
<!-- R2B_THEATRE seed=42 -->
<!-- R2B_THEATRE window_days=90 -->
<!-- R2B_THEATRE baseline=R2B 1 section, 1 theatre -->
<!-- R2B_THEATRE arms=1/1;2/1;2/2;4/2 -->
Thirty replications of 360 simulated days at each of four R2B establishments per unit, at control seed 42, under both the shipped configuration and the `high_intensity` profile, R2E held at its shipped establishment. The arms add one step at a time to the shipped single section and theatre: a second section, which covers the other shift; a second theatre at two sections, which gives a casualty a room to wait in for the section on shift rather than being sent on to R2E, `build_env()` putting a unit's sections on alternate shifts; and four sections at two theatres, two on each shift, which is a second operation at once. Four sections at one theatre is not an arm: with one room the second section on shift has nowhere to operate, and a short run reproduced two sections at one theatre exactly. The counts enter through `elms.r2b.sub_elms.surg.qty` and `elms.r2b.beds.ot.qty`, applying to every R2B unit and set on the resolved configuration before `build_environment()` by setters that fail rather than return the configuration unchanged. Invoked as:

```
Rscript scripts/run_r2b_theatre_sweep.R --refresh-baseline
Rscript scripts/run_r2b_theatre_sweep.R --scenario high_intensity --refresh-baseline
```

Each replication is reduced inside the forked worker by the operating theatre sweep's reduction (`reduce_ot_bed_replication()`) with the R2B theatres' occupancy over the closing window added, and each R2E pool is classified by the late-half fit of [Classifying Stability](#classifying-stability). No R2B queue is reported, a single section's members and a pool of sections being different resources, so the wait for a section shows as the diversions it replaces. Every arm is compared with the shipped establishment, and each step with the arm before it; the off-shift diversions and the pre-open hold are zero by construction at two or more sections and are not among the paired responses. Holm's adjustment is taken over every row of each intensity's paired file. The arms are paired on one control seed each and do not share a casualty stream. The shipped arm and the arm at two sections and one theatre are the [surgical team sweep's](#surgical-team-establishment-sweep) shipped and second R2B section configurations under the same seed, and `tests/checks/check_r2b_theatre_protocol.R` asserts that they reproduce its tracked replications at both intensities in every response the two share, and that each count set is the capacity the model builds. Each finished replication is saved as it completes under `outputs/checkpoints/` (untracked). The tracked evidence set is `data/r2b_theatre/`.

### Surgical Package Sweep

<!-- PACKAGE replications=30 -->
<!-- PACKAGE days=360 -->
<!-- PACKAGE seed=42 -->
<!-- PACKAGE window_days=90 -->
<!-- PACKAGE scenario=high_intensity -->
<!-- PACKAGE baseline=Shipped -->
<!-- PACKAGE arms=1/1/3/2/4;2/2/3/2/4;2/2/4/2/4;2/2/4/2/12;2/2/6/3/4;2/2/6/3/12 -->
Thirty replications of 360 simulated days at each of six establishments, at control seed 42, under the `high_intensity` profile alone, the intensity at which each piece resolves a change in deaths of wounds on its own. Every arm past the shipped establishment carries the R2B package of the [R2B second theatre sweep](#r2b-second-theatre-sweep), two sections and two theatres per unit, and adds to it, in turn, a fourth R2E section; a fourth section with twelve R2E intensive care beds; six R2E sections with a third theatre; and six sections and three theatres with twelve intensive care beds. The R2E holding beds keep the shipped 30, the [surgery and post-operative bed sweep](#surgery-and-post-operative-bed-sweep) having found more holding beds to buy nothing behind added surgery. The five counts enter through the fields the earlier sweeps set, each by the setter of the sweep that owns it, every one failing rather than returning the configuration unchanged. Invoked as:

```
Rscript scripts/run_surgical_package_sweep.R --refresh-baseline
```

Each replication is reduced inside the forked worker by the R2B second theatre sweep's reduction, and each R2E pool is classified by the late-half fit of [Classifying Stability](#classifying-stability). Every arm is compared with the shipped establishment; each R2E addition with the R2B package alone, the comparison that prices it once R2B keeps its surgery forward; each twelve-bed arm with the same surgery at four beds; and six sections and three theatres with four sections. Holm's adjustment is taken over every row of the experiment's paired file. The arms are paired on one control seed each and do not share a casualty stream. The shipped arm and the R2B package alone are the R2B second theatre sweep's shipped and two-section, two-theatre configurations under the same seed, and `tests/checks/check_surgical_package_protocol.R` asserts that they reproduce its tracked high-intensity replications in every response the two share, and that each count set is the capacity the model builds. Each finished replication is saved as it completes under `outputs/checkpoints/` (untracked). The tracked evidence set is `data/surgical_package/`.

### Critical-Care Places per Sortie Sweep

<!-- AIRLIFT_PLACES replications=30 -->
<!-- AIRLIFT_PLACES days=360 -->
<!-- AIRLIFT_PLACES seed=42 -->
<!-- AIRLIFT_PLACES window_days=90 -->
<!-- AIRLIFT_PLACES baseline=36/54, 7 days -->
<!-- AIRLIFT_PLACES arms=36/54/7;45/45/7;54/36/7;72/18/7;36/54/3;45/45/3;54/36/3;72/18/3 -->
Thirty replications of 360 simulated days at each of eight arms, at control seed 42, under the shipped default configuration and again under the `high_intensity` profile. Each arm splits the C-17A's 90 places between the critical-care and standard pools, 36/54 (shipped), 45/45, 54/36 or 72/18, and flies at the shipped weekly interval or every three days; the three-day column measures whether flying more often substitutes for reconfiguring the aircraft, and the 72/18 split whether the standard route then collapses in its turn. The split enters through the configured airframe's capacity block in `role4`, set after `build_environment()` by `set_airframe_places()`, which fails on an unknown airframe or a split that does not sum to the airframe's places, and the interval through `role4.ame.schedule_interval_days`. Invoked as:

```
Rscript scripts/run_airlift_places_sweep.R --refresh-baseline
Rscript scripts/run_airlift_places_sweep.R --scenario high_intensity --refresh-baseline
```

Each replication is reduced inside the forked worker to the strategic airlift sweep's responses (`reduce_airlift_replication()`), each route's backlog averaged over the closing 90 days, the deaths of wounds of casualties awaiting airlift and in total, R2E intensive care and holding occupancy over the same window, and the Role 4 census by ward over that window, its bed-days during the campaign and the load left after it, the casualties awaiting airlift on the last day being flown out at the arm's own interval and split as the [Role 4 bed demand](#role-4-bed-demand) measurement flies them; each route's daily backlog is kept. Every campaign's routes are classified collapsed or not by the rule of the [Strategic Airlift Reliability Sweep](#strategic-airlift-reliability-sweep), the materiality condition judged against the places that arm's sorties open on the route rather than the shipped 36 and 54. Every arm is compared with the shipped split at the weekly interval, Holm's adjustment taken over every row of the experiment's paired file. The arms are paired on one control seed each and do not share a casualty stream. The shipped split at either interval is a configuration the strategic airlift sweep also ran under the same seed, and `tests/checks/check_airlift_places_protocol.R` asserts that its replications reproduce that sweep's in every response the two share, and that the shipped weekly arm reproduces the Role 4 demand measurement's census in every replication. Each finished replication is saved as it completes under `outputs/checkpoints/` (untracked). The tracked evidence set is `data/airlift_places/`.

### Priority 1 Triage Share Sweep

<!-- TRIAGE replications=30 -->
<!-- TRIAGE days=360 -->
<!-- TRIAGE seed=42 -->
<!-- TRIAGE window_days=90 -->
<!-- TRIAGE baseline=P1 65% -->
<!-- TRIAGE p1_shares=0.15;0.30;0.45;0.65 -->
Thirty replications of 360 simulated days at each of four Priority 1 shares of the background triage split, at control seed 42, under the shipped default configuration and again under the `high_intensity` profile. The arms are 0.15, 0.30, 0.45 and 0.65 (shipped), and the remainder is divided between Priority 2 and Priority 3 in the shipped ratio of 20 to 15, so the arms vary acuity without also reshaping the rest of the split; the lowest arm lies inside the comparator ranges the system reference cites for the split ([Casualty Priorities](../README.md#casualty-priorities)). The split enters through `vars.r1.priority` and is set on the described configuration by `set_priority_split()`, which fails where the split cannot be found or does not sum to one rather than returning the configuration unchanged; the shipped arm's split is the shipped one exactly, so that arm reproduces the shipped configuration draw for draw. Invoked as:

```
Rscript scripts/run_triage_sweep.R --refresh-baseline
Rscript scripts/run_triage_sweep.R --scenario high_intensity --refresh-baseline
```

The split governs wounded and non-battle injured casualties only, disease and battle fatigue taking their own priority rule, and the casualty surge split ships disabled and is not swept. Everything else is held at its shipped value, the died-of-wounds base rates and care multipliers, the surgical need rates and the damage control rates by priority included, so the sweep measures the triage mix alone. Because the base rates and the post-operative multiplier were fitted at the shipped mix ([Calibration](../README.md#calibration)), each arm also reports its treated-cohort died-of-wounds rate, the mean of its per-replication rates with a Student $t$ interval, and the share of its expected deaths accrued after surgery. These are a diagnostic of how far the calibration moves with the mix; no arm is refitted.

Each replication is reduced inside the forked worker to one row of responses and a daily series of the R2E theatre, intensive care and holding queues and the post-operative and staging overflow behind them. The responses extend the intensive care bed sweep's set with the R2B diversions and operations of the hold window reduction, the R2E theatre queue, deaths of wounds per wounded casualty, the mean time from arrival to first incision over the casualties operated on, the share of casualties requiring surgery who were operated on, the critical airlift backlog at the close and the peak Role 4 intensive care census. Each pool's daily series is classified by the late-half fit of [Classifying Stability](#classifying-stability). The arms are paired on one control seed each, and a changed priority alters downstream branching and so the draws a replication takes, so the arms do not share a casualty stream and the pairing removes only the variance the shared parent seed carries. Each finished replication is saved under `outputs/checkpoints/` (untracked), so an interrupted run resumes at the replication in flight. `tests/checks/check_triage_sweep_protocol.R` asserts the protocol against these markers, that every arm keeps the shipped ratio, and that the shipped arm equals the intensive care bed sweep's shipped arm replication by replication. The tracked evidence set is `data/triage_split/`.

### Post-Definitive Intensive Care Share Sweep

<!-- POST_DEFINITIVE replications=30 -->
<!-- POST_DEFINITIVE days=360 -->
<!-- POST_DEFINITIVE seed=42 -->
<!-- POST_DEFINITIVE window_days=90 -->
<!-- POST_DEFINITIVE baseline=ICU share 100% -->
<!-- POST_DEFINITIVE shares=0.25;0.50;0.75;1.00 -->
Thirty replications of 360 simulated days at each of four shares of the operated cohort owed intensive care after the definitive repair, at control seed 42, under the shipped default configuration and again under the `high_intensity` profile. The arms are 0.25, 0.5, 0.75 and 1 (shipped). The shipped share is an upper bound, and the arms bracket the one open-access comparator the system reference cites rather than estimating the share ([R2E Heavy Trajectory](../README.md#r2e-heavy-trajectory)). The share enters through `vars.r2eheavy.post_definitive_icu.share` and is set on the described configuration by `set_post_definitive_share()`, which fails where the share cannot be found or lies outside 0 to 1 rather than returning the configuration unchanged. At the shipped share no draw decides the need, so the shipped arm reproduces the shipped configuration draw for draw. Invoked as:

```
Rscript scripts/run_post_definitive_sweep.R --refresh-baseline
Rscript scripts/run_post_definitive_sweep.R --scenario high_intensity --refresh-baseline
```

Below the shipped share, each casualty owed the episode is drawn as needing intensive care with that probability, and one who does not recovers on the ward, in a holding bed or in overflow, for the same requirement. Everything else is held at its shipped value, the intensive care and holding establishments and the died-of-wounds multipliers included, so the sweep measures the share alone. Each replication is reduced inside the forked worker to the intensive care bed sweep's responses and daily series, with the ward recoveries, those of them taken in overflow, the casualties placed for the intensive care episode and the holding occupancy split over the whole campaign: the bed-days of post-definitive care (ward recoveries included, and separately), in-theatre recovery, the wait for airlift and post-operative stabilisation. Each pool's daily series is classified by the late-half fit of [Classifying Stability](#classifying-stability). The arms are paired on one control seed each, and below the shipped share the draw each casualty takes shifts every draw after it, so the arms do not share a casualty stream and the pairing removes only the variance the shared parent seed carries. Each finished replication is saved under `outputs/checkpoints/` (untracked), so an interrupted run resumes at the replication in flight. `tests/checks/check_post_definitive_sweep.R` asserts the protocol against these markers, that ward recoveries rise as the share falls, and that the shipped arm equals the intensive care bed sweep's shipped arm replication by replication. The tracked evidence set is `data/post_definitive/`.

### Forward Evacuation Delay Sweep

<!-- EVAC_DELAY replications=30 -->
<!-- EVAC_DELAY days=360 -->
<!-- EVAC_DELAY seed=42 -->
<!-- EVAC_DELAY window_days=90 -->
<!-- EVAC_DELAY baseline=No delay -->
<!-- EVAC_DELAY hours=0;6;24;72;168;336;720 -->
<!-- EVAC_DELAY spread=0.5;1.5 -->
Thirty replications of 360 simulated days at each of seven forward evacuation delays, at control seed 42, under the shipped default configuration and again under the `high_intensity` profile. The arms are no delay (shipped), six hours, one day and three, seven, fourteen and thirty days. Each arm's delay is triangular from half to one and a half times its nominal value with that value as the mode, so the arms differ in scale rather than in shape and the nominal value is the mean. Six hours to fourteen days span the reported range and thirty days is an informed upper bound ([Core Trajectory](../README.md#core-trajectory)). The delay enters through `vars.r1.evacuation_delay` and is set on the described configuration by `set_evacuation_delay()`, which fails where the block cannot be found or the delay is not a number of at least zero rather than returning the configuration unchanged; with no delay the wait is not built, so that arm reproduces the shipped configuration draw for draw. Invoked as:

```
Rscript scripts/run_evac_delay_sweep.R --refresh-baseline
Rscript scripts/run_evac_delay_sweep.R --scenario high_intensity --refresh-baseline
```

Every casualty is held for its drawn delay after R1 treatment and the R1 died-of-wounds check, seizing no vehicle, before the road move to Role 2; battle fatigue casualties wait without risk. The prolonged-care multiplier and everything else are held at their shipped values, so the sweep measures the delay alone. Each replication is reduced inside the forked worker to the triage share sweep's responses and a daily series of the R2B theatres, holding beds and reception overflow and of the R2E theatres, intensive care, holding beds and the overflow behind them, with the casualties held forward, those who died while held, the mean delay drawn and the PMV ambulance fleet's utilisation over the campaign. The time to first incision is measured from arrival and so carries the delay. Each pool's daily series is classified by the late-half fit of [Classifying Stability](#classifying-stability). The arms are paired on one control seed each, and with the delay on each casualty draws its delay and the wait moves every later event, so the arms do not share a casualty stream and the pairing removes only the variance the shared parent seed carries. Each finished replication is saved under `outputs/checkpoints/` (untracked), so an interrupted run resumes at the replication in flight. `tests/checks/check_evac_delay_sweep.R` asserts the protocol against these markers, that no casualty boards an ambulance before its wait ends, and that the arm without a delay equals the triage share sweep's shipped arm replication by replication. The tracked evidence set is `data/evac_delay/`.

### Damage Control Rate Sweep

<!-- DCS_RATE replications=30 -->
<!-- DCS_RATE days=360 -->
<!-- DCS_RATE seed=42 -->
<!-- DCS_RATE window_days=90 -->
<!-- DCS_RATE baseline=Shipped -->
<!-- DCS_RATE scales=0.0;0.5;1.0;all -->
Thirty replications of 360 simulated days at each of four damage control settings, at control seed 42, under the shipped default configuration and again under the `high_intensity` profile. Three arms multiply every priority's damage control rate by zero (single-stage surgery only), a half (about the civilian share the shipped rates are anchored on) and one (shipped), holding the ratio across priorities at its shipped value so that the arms differ in scale rather than shape; the fourth sets every rate to one (all damage control). The rates are set on the described configuration by `set_dcs_scale()`, which caps a scaled rate at one and fails where a rate cannot be found or the scale is not a number of at least zero rather than returning the configuration unchanged. A rate of zero or one takes no random draw, so the single-stage and all damage control arms differ from a staged arm in the operations performed rather than in the draws that decide them. Invoked as:

```
Rscript scripts/run_dcs_rate_sweep.R --refresh-baseline
Rscript scripts/run_dcs_rate_sweep.R --scenario high_intensity --refresh-baseline
```

The died-of-wounds model and everything else are held at their shipped values, and any operation moves a casualty into the same post-operative care state, so the sweep measures the theatre and intensive care demand the pathway creates and its consequences. Each replication is reduced inside the forked worker to the triage share sweep's responses and daily series of the R2E theatres, intensive care, holding beds and the overflow behind them, with the realised damage control share and the R2E second operations. Each pool's daily series is classified by the late-half fit of [Classifying Stability](#classifying-stability). The arms are paired on one control seed each, and a scaled rate draws a pathway for every operated casualty, so the arms do not share a casualty stream and the pairing removes only the variance the shared parent seed carries. Each finished replication is saved under `outputs/checkpoints/` (untracked), so an interrupted run resumes at the replication in flight. `tests/checks/check_dcs_rate_sweep.R` asserts the protocol against these markers, that each arm sets the rates it names and nothing else, that the realised share follows the rates, and that the shipped arm equals the triage share sweep's shipped arm replication by replication. The tracked evidence set is `data/dcs_rate/`.

### High-Intensity Mortality Under Okinawa's Flow and Capacity

<!-- OKINAWA_FLOW replications=30 -->
<!-- OKINAWA_FLOW days=360 -->
<!-- OKINAWA_FLOW seed=42 -->
<!-- OKINAWA_FLOW window_days=90 -->
<!-- OKINAWA_FLOW anchor_days=82 -->
<!-- OKINAWA_FLOW anchor_replications=50 -->
<!-- OKINAWA_FLOW anchor_seeds=42;777;20260808 -->
<!-- OKINAWA_FLOW baseline=Shipped -->
<!-- OKINAWA_FLOW scenario=high_intensity -->
<!-- OKINAWA_FLOW arms=shipped;daily;daily_beds4;daily_beds4_surg2;daily_beds4_single;daily_beds4_single_r2e2;daily_all8 -->
Seven arms of the `high_intensity` profile, each measured under two protocols. The arms bring the profile's evacuation tempo, capacity and surgical pathway towards Okinawa's one step at a time: the shipped configuration (a sortie every seven days); daily sorties; daily sorties with the R2B and R2E intensive care and holding beds multiplied by four, Okinawa having fielded 3.3 to 4.3 times the model's beds per daily battle casualty; that arm with R2B and R2E theatres and surgical sections doubled; that bed arm with single-stage surgery, every priority's damage control rate set to zero since damage control surgery postdates 1945; the single-stage arm with two R2E surgical sections instead of three, 0.8 times the shipped sections and the upper end of an informed estimate of Okinawa's surgical teams per daily casualty; and daily sorties with every section, bed pool and vehicle multiplied by eight, at which no pool queues. The bed ratio, the pathway and the surgical ratio are set from the historical record before the arms are run, so an arm's rate is a prediction rather than a fit. The establishment counts are set on the resolved configuration before the resources are built (`set_okinawa_establishment()`), and the sortie interval and damage control rates on the described one (`set_okinawa_variables()`); each fails where it cannot find what it sets rather than leaving the shipped value in force. Invoked as:

```
Rscript scripts/run_okinawa_flow.R --refresh-baseline
```

The sustained protocol runs 30 replications of 360 days at control seed 42 per arm, each reduced inside the forked worker to the triage share sweep's responses and daily series, with the treated casualties who died awaiting strategic airlift; each R2E pool's daily series is classified by the late-half fit of [Classifying Stability](#classifying-stability), and every arm is differenced against the shipped arm within replication. The arms are paired on one control seed each, but a changed establishment, tempo or pathway changes the draws each replication takes, so they do not share a casualty stream and the pairing removes only the variance the shared parent seed carries. The anchor protocol is the calibration check's: the treated-cohort rate pooled over three measurements of 50 replications at Okinawa's 82 days, at control seeds 42, 777 and 20260808, with the replication seeds drawn exactly as the replication framework draws them, so the shipped arm reproduces the high-intensity measurement of [Treated-Cohort Mortality at the Sustained Horizon](#treated-cohort-mortality-at-the-sustained-horizon) at the anchor horizon. Each anchor replication is reduced inside its worker to the cohort's counts, since an arm at eight times the establishment carries monitoring data beyond what the parent can hold. Each finished replication is saved under `outputs/checkpoints/` (untracked), so an interrupted run resumes at the replication in flight. `tests/checks/check_okinawa_flow.R` asserts the protocol against these markers, that each arm sets exactly the counts and variables it names, that the setters refuse what they cannot apply, and that the shipped arm's anchor rate reproduces the calibration check's. The tracked evidence set is `data/okinawa_flow/`.

### Adequacy Verdict Criteria

<!-- ADEQUACY util_marginal=0.85 -->
<!-- ADEQUACY empty_marginal=0.5 -->
<!-- ADEQUACY util_over=0.1 -->
<!-- ADEQUACY empty_over=0.95 -->
<!-- ADEQUACY queue_marginal=0.25 -->
<!-- ADEQUACY queue_inadequate=1 -->
<!-- ADEQUACY queue_over=0.05 -->
<!-- ADEQUACY export_marginal=0.25 -->
<!-- ADEQUACY export_inadequate=0.5 -->
<!-- ADEQUACY backlog_marginal=1 -->
<!-- ADEQUACY material_uplift=0.1 -->
<!-- ADEQUACY places_per_sortie=90 -->
<!-- ADEQUACY sortie_interval_days=7 -->
<!-- ADEQUACY r2e_sections=3 -->
<!-- ADEQUACY campaign_days=360 -->
The adequacy matrix of the planning paper assigns each of ten elements of the deployed system a verdict at each casualty intensity, and runs no simulation of its own: `build_adequacy_matrix()` reads the tracked sustained-operations series, queue clearance, transport holder and hold window evidence, so a verdict cannot differ from the evidence beneath it. The criteria are applied in the order the table gives, the first that holds deciding the verdict, and each threshold is an informed estimate under this project's source prioritisation, since no open-access source states one for a deployed trauma system. The one with a documented basis is the 85% utilisation level, the saturation-risk reading of the README's operating theatre utilisation metric.

| Evidence | Inadequate | Marginal | Over-provisioned |
|---|---|---|---|
| Bed or theatre pool | Queue classified drifting upward, by a material amount where the pool has a throughput unit | Closing 90-day utilisation at or above 85%, or queue empty for under 50% of the campaign | Utilisation under 10% and queue empty for at least 95% |
| Element with a queue (R1 staff, transport, integral evacuation) | Mean queue at or above 1 | Mean queue at or above 0.25, or utilisation at or above 85% | Utilisation under 10% and mean queue under 0.05 |
| R2B surgery | At least 50% of casualties requiring surgery routed past R2B | At least 25% routed past | Under 25% routed past and theatre utilisation under 10% |
| Strategic airlift | Backlog classified drifting upward by a material amount | Settled backlog of at least 1 casualty, or a drift below the material amount | Not applicable |

A drift is material where the sizing estimate below reaches a tenth of the element's throughput unit: a tenth of a surgical section for the R2E theatres and a tenth of a stream of one sortie per interval for the strategic airlift. A drift below that floor is marginal rather than inadequate, because the classification judges a trend by its interval and by its size relative to its own level, so a negligible slope on a small level can be classified drifting, and a verdict of inadequate whose remedy rounds to nothing is not one a planner can act on. A bed pool has no per-bed throughput to size against, so any drift of its queue or overflow is inadequate. An element not meeting any criterion is adequate, which states that no sustained backlog forms and that the element has headroom, not that no casualty waits. The shared transport fleets and the integral evacuation elements take the worst verdict of their members. R2B surgery is judged by the casualties routed past it because the routing policy sends a casualty rearward when the theatre is busy or its team is off shift, so the forward theatre cannot queue and its shortfall appears as exported demand; its utilisation is the 24-hour room occupancy. Role 4 carries no verdict, because the model sets the demand placed on the national support base and assigns it no capacity.

The sizing estimate for an inadequate element divides its shortfall per day, the late-half slope of the 30-day block means over the block length (or for R2B surgery the casualties routed past per day), by the throughput delivered per day: the first surgeries performed at R2E per day for the surgical sections, which the shipped establishment fields three of, and the places of one sortie over the sortie interval (90 casualties over 7 days) for the strategic airlift. It is an estimate of the lower bound, because it prices the pool in isolation and the pools are coupled: relief at one lets casualties through to the next. Where a sweep has measured the establishment, the table states the shortfall per day across the swept counts and the count at which a straight line through them reaches zero, an extrapolation beyond the tested range and labelled as such. `tests/checks/check_planning_implications.R` asserts that these constants equal the markers above, that each verdict function is correct on hand-computed inputs, that the matrix covers every element, and that every inadequate cell has a sizing row.

### Casualty Surge Event Stress Test

<!-- CASUALTY_SURGE replications=30 -->
<!-- CASUALTY_SURGE days=360 -->
<!-- CASUALTY_SURGE seed=42 -->
<!-- CASUALTY_SURGE arms=0,0.2 -->
30 replications of 360 simulated days per arm at control seed 42, under the shipped default configuration with one override: `casualty_surge.event.rate_per_day` set to 0.2 events per day, a mean of five days between events, against a background-only arm at the shipped value of 0. Invoked as:

```
Rscript scripts/run_casualty_surge.R --refresh-baseline
```

The count is derived rather than assumed. The responses are died-of-wounds rates, each the mean of the per-replication rates with a Student $t$ interval, every replication of the injected arm carrying deaths among event casualties at this horizon (at least 47). The derivation uses their per-replication standard deviation measured on the experiment itself: 0.0017 for the ordinary casualty rate in the background-only arm, 0.0029 for the ordinary rate and 0.0046 for the event casualty rate in the injected arm. Setting the half-width $z s / \sqrt{n}$ equal to a tenth of a percentage point requires 12, 32 and 81 replications respectively, so the 30 replications per arm resolve the ordinary rates to about a tenth of a point and the event rate to about a sixth, which is the resolution the comparison is read at. `--refresh-baseline` is the only way to write the tracked `data/casualty_surge/`, and it runs the protocol above rather than whatever arguments accompany it.

Injection ships disabled, so everything in this experiment needs that override, the illustrative single run and `images/casualty_surge_events.png` included, and none of it can be reproduced by a shipped-configuration run. That makes this figure the one tracked image `run.R --refresh-baseline` cannot write; `scripts/run_casualty_surge.R --refresh-baseline` writes it alongside the replicated evidence set, at the module's own seed and horizon.

#### Event Size Sweep

<!-- CASUALTY_SURGE_SIZE replications=30 -->
<!-- CASUALTY_SURGE_SIZE days=360 -->
<!-- CASUALTY_SURGE_SIZE seed=42 -->
<!-- CASUALTY_SURGE_SIZE rate=0.2 -->
<!-- CASUALTY_SURGE_SIZE sizes=10,20,40,60,90,120,180 -->
The 20 to 60 casualty range of an injected event is an informed estimate, so the stress test above cannot say how large an event must be before care degrades. The sweep fixes `casualty_surge.event.min_cas` and `max_cas` at one value, so that the response is a function of size alone, and runs 30 replications of 360 simulated days at each of seven sizes at control seed 42, with the stress test's injection rate of 0.2 events per day, beside a no-event arm. Each response is the died-of-wounds rate of event and ordinary casualties, the mean of the per-replication rates with a Student $t$ interval, and the largest four-hour mean queue of each of four pools over the campaign, with a Student $t$ interval across replications. Peaks are taken over the whole campaign because an event falling outside a closing window would otherwise be missed. Invoked as:

```
Rscript scripts/run_casualty_surge_size_sweep.R --refresh-baseline
```

Each size is checkpointed as it completes and resumed rather than re-run. `--refresh-baseline` is the only way to write the tracked size sweep files in `data/casualty_surge/`, and it runs the protocol above rather than the caller's arguments. Events are rebuilt from the event identifier the generator assigns each casualty, not from arrival gaps, since two events starting within one injection window of each other would otherwise be read as a single event larger than the configured size; `tests/checks/check_surge_event_size.R` defends that.

The casualty count drawn for an event is its total, not the number of survivors. A configured share, `casualty_surge.event.kia_fraction`, arrives killed at or near the point of injury and goes to the mortuary pathway rather than through triage. 

---

The comparison sorts casualties by origin rather than by a strict time window around each event (see the assumption note in `summarise_casualty_surge_events()`, `R/analysis_run_flow.R`). The gap-based reconstruction the analysis pipeline applies to recover events from a single campaign has one known failure mode, reading two closely spaced events as one.

### Treated-Cohort Mortality at the Sustained Horizon

The died-of-wounds base rates are fitted with `scripts/calibrate_dow.R`, the post-operative multiplier held beneath its ceiling (see [Died-of-Wounds Calibration](#died-of-wounds-calibration)), and confirmed with `tests/checks/check_dow_calibration.R`, which measures each profile over the length of the campaign its anchor describes, 30 days for the default against Ajax Bay and 82 days for `high_intensity` against Okinawa; the check pools three independent measurements of 50 replications and fails where the default's interval excludes the rate it is fitted to, where `high_intensity` overshoots its bound, or where the post-operative share exceeds its ceiling. The results paper reports two measurements side by side, each tracked and each labelled by its horizon. The first is the check's own at the anchor horizons, `Rscript tests/checks/check_dow_calibration.R --write-csv data/calibration/dow_calibration_anchor.csv`, three measurements of 50 replications per profile pooled to 150. The second is the same procedure at 360 days, `Rscript tests/checks/check_dow_calibration.R --days 360 --reps 10 --write-csv data/calibration/dow_calibration.csv`, with three measurements of 10 replications per profile pooled to 30. The two use different replication counts for the same reason: a 30-day campaign at the moderate intensity carries one or two deaths per replication, many carrying none, so the per-replication rate is sparse and skewed and fifty replications per measurement are needed for its Student $t$ interval to cover, while a 360-day campaign accumulates about twelve times the deaths, so ten replications per measurement give an interval of comparable width. The 360-day measurement is reported as a result and is not a pass condition, since the anchor does not describe a campaign of that length; reporting it beside the anchor-horizon one keeps a sustained-horizon rate from being read against an anchor defined at another horizon.

### Died-of-Wounds Calibration

The care-state model (README [Died of Wounds](../README.md#died-of-wounds)) has two groups of values set against targets rather than taken from a source: the base rates, a death rate per day of untreated injury for each priority, and the post-operative multiplier. `scripts/calibrate_dow.R` searches for them with bracketing root searches, false position with the Illinois modification. The Priority 1 base rate, the Priority 2 and 3 rates following at fixed ratios, is searched until the pooled treated-cohort rate meets its target; the post-operative multiplier can be searched in alternation with it until the share of the treated cohort's expected deaths that accrue after surgery meets a stated share. The measurement is the regression check's own (`R/dow_calibration.R`): three independent measurements of 50 replications over 30 days, the horizon the Ajax Bay anchor describes, at control seeds held fixed across the search so that each response varies with the values rather than with the draw. The post-operative share is an expected count, each check's death probability divided between the risk banked before and after surgery and summed over the cohort, so it carries no Bernoulli noise; the treated-cohort rate carries sampling noise ([Replication Count and Resolution](#replication-count-and-resolution)), so its search stops when the rate is within a stated tolerance of the target. `tests/checks/check_dow_fitter.R` asserts that each search recovers a value it is known to be able to find, and that the assertion rejects a search that is deliberately wrong.

The rate target is the Ajax Bay treated-cohort rate of 0.46% (README [Calibration](../README.md#calibration)), an upper bound fitted as the campaign's value because it is the one treated-cohort figure from the campaign and era of care the default models. The post-operative multiplier is held at 0.01548 rather than searched for: the 20% of thirty-day deaths that fall after the first day counts deaths after strategic evacuation, which the model's treated cohort does not include, so it bounds the model's post-operative share from above rather than giving its value (README [Calibration](../README.md#calibration)), and the check asserts it as a ceiling. The base rate alone was therefore searched, from the previously fitted value:

```
Rscript scripts/calibrate_dow.R --scenario default --hold-post-op
```

The search gave the following.

| Search | Evaluations | Result | Treated-cohort rate | Post-operative share |
|---|---|---|---|---|
| Priority 1 base rate, multiplier 0.01548 | 3 | 0.02774 per day | 0.448% [0.379%, 0.517%] | 12.5% |

The shipped base rates are those of the search's result. `high_intensity` carries no fit of its own: it shares the default's mortality model and differs from it in casualty generation alone, so its mortality is a model output, checked against Okinawa's 3.4% as an upper bound over that campaign's 82 days rather than fitted to it.

### Sensitivity Screens

Two screens rank the model's parameters by their influence on its responses. A Morris elementary effects screen over every screened parameter identifies the influential few cheaply [[14]](#references), and a Sobol variance decomposition over the leading cluster that screen resolves apportions each response's variance among them [[15]](#references). Both run under the shipped default configuration over the 360-day campaign every other experiment uses, and neither is reported as evidence, for the reasons set out at the end of this section.

<!-- SENSITIVITY morris_trajectories=20 -->
<!-- SENSITIVITY morris_parameters=79 -->
<!-- SENSITIVITY morris_points=1600 -->
<!-- SENSITIVITY morris_replications=4 -->
<!-- SENSITIVITY sobol_n=96 -->
<!-- SENSITIVITY sobol_parameters=9 -->
<!-- SENSITIVITY sobol_points=1056 -->
<!-- SENSITIVITY sobol_replications=4 -->
<!-- SENSITIVITY days=360 -->
The Morris screen runs 20 trajectories on a four-level grid with a jump of two over 79 parameters, which is 1,600 design points ($20 \times 80$), with 4 replications of 360 days at each point and the replication seed unpinned. Each point is reduced to a set of responses (queues and utilisation by resource pool, dwell times, return-to-duty and died-of-wounds rates, the surgical delivery share, strategic evacuation and national support base measures), and the ranking for each is the mean absolute elementary effect $\mu^*$ with the standard deviation $\sigma$ of the effects. A response that does not vary across the design, such as the R2B theatre queue, is flagged as degenerate and excluded from ranking rather than reported with an arbitrary order. Parameters that are components of a simplex-constrained composition enter as balance coordinates, so every sampled composition stays on the simplex.

**Why the primary response is the R2E theatre queue.** The ranking that selects the Sobol columns is made on one response, and surgery is the criterion chosen: delivering it is the purpose of a deployed trauma system and the theatre is the capability every other pool exists to feed, the evidence for which is cited with the Model Outputs criteria in the [README](../README.md#model-outputs). The R2E theatre queue is the only theatre queue that varies, because the R2B queue is zero at every one of the 1,600 design points. A queue length is a proxy for the delay a casualty experiences and does not capture deferral, diversion or death before theatre, so the screen also ranks `surgery_delivery_rate`, the share of casualties requiring surgery who were operated on in theatre, and the rankings on time to first surgical incision, died of wounds and the binding holding and intensive care pools are written beside both. The two rankings lead with different parameters, the queue with the surge rate and the delivery share with the Priority 1 evacuation decision, so the queue remains the primary response for the selection, which is a statement about theatre load, and the Sobol columns are widened by the parameter that leads the delivery ranking rather than replaced.

**Reductions from the 30-day design, and why.** The screens previously ran at 30 days on the ground that the default's load sat on the converging side of the sustained-operations boundary. They were re-run at 360 days because the parameters that act through accumulation (recovery durations, the evacuation policy, holding establishment and sortie reliability) cannot register in a month,. Two reductions kept the cost tractable on four cores. The Morris screen runs 4 replications per point rather than 5: at the sustained horizon one replication of a point often runs several times longer than the rest, so the screen evaluates four design points at once, each running its replications in turn in one worker, and a fourth replication per point fills the four cores where a fifth would add a round; the elementary effects are differences between design points, whose replication noise falls as the square root of the replications per point, so the reduction widens each effect's noise by about a twelfth. The Sobol decomposition runs at $N = 96$ rather than 800, the largest the compute allowed, a 360-day point costing about a hundred times a 30-day one; it was not sized from the separation test, which instead reports what a resolving design would need. A point evaluated this way seeds its stream from its own index, so the screens reproduce from their seed whatever the number of workers or the resumes they took, and so, as set out below, no two points share random numbers. The delivery share in the Morris cache was computed over the arrivals monitor's rows rather than over casualties, counting a casualty still in the system at the close twice; re-evaluating four of its points under the shipped definition moved the share by at most $2 \times 10^{-4}$, which bounds the change in any $\mu^*$ well inside its standard error, and reproduced every other response exactly. Those four points, and the thirteen evaluated before the screen moved to seeded concurrent evaluation, carry the shipped definition.

The Morris screen took about 78 hours of wall clock on four cores and is invoked as:

```
Rscript scripts/run_sensitivity.R --point-workers 4 --cache-dir outputs/cache/morris_r20_d360
```

The Sobol decomposition runs on a Saltelli design with $N = 96$ over 9 columns, which is 1,056 design points ($96 \times 11$), with 4 replications of 360 days at each point, the Sobol 2007 estimator, and 1,000 bootstrap resamples for the intervals. The columns are the leading cluster of the Morris ranking on the R2E operating theatre queue, ranks 1 to 7, together with the second coordinate of the triage composition, which enters as a single object sampled from a Dirichlet distribution because one of its coordinates falls inside the cluster, and `pri1_evac_prob`, which leads the surgical delivery ranking and stands tenth on the queue. It decomposes the queue, the surgical delivery share and transport utilisation, took about 70 hours on four cores, and is invoked as:

```
Rscript scripts/run_sobol_decomposition.R
```

Two further scripts defend the decomposition's reading. `scripts/compare_sobol_estimators.R` recomputes the cached responses under the Jansen and Martinez estimators, which share the design and so cost no further simulation. `scripts/test_sobol_separation.R` bootstraps the design rather than the indices, so that two indices estimated from the same evaluations keep their correlation, and reports the sample size each unestablished separation would require. Replication noise is measured from the per-point standard deviations the decomposition's cache records, which the decomposition reports as the ratio of the median within-point standard error to the across-design standard deviation of each response, the cache's own spread making a separate re-evaluation of points at many replications unnecessary at this sample size. A screen that takes days is protected against its environment by `scripts/screen_cache.sh` and `scripts/supervise_screen.sh`, which checkpoint the design point cache onto its own git ref and restore it before each attempt; `tests/checks/check_screen_cache.R` and `tests/checks/check_screen_order.R` assert that a resumed screen re-evaluates nothing and that the design and its evaluation order repeat at one control seed. The tracked evidence sets are `data/sensitivity/morris_r20_d360/` and `data/sensitivity/sobol_n96_d360/`, and `tests/checks/check_sensitivity_protocol.R` asserts that the design parameters above are the ones their run metadata records; these screen checks run in the weekly slow suite rather than on every pull request, the code being kept runnable as unsupported tooling.

**Why the screens were set aside.** Neither screen is reported as evidence for any finding, for two reasons that a re-run at the same design would not remove. The first is the seeding. Both tracked screens were evaluated four design points at a time, and under that arrangement each point seeds its stream from its own index, so the two points of every elementary effect run on different random numbers and each effect carries the full replication noise of both [[10]](#references); sequential evaluation would have shared a seed vector between points, but the concurrent evaluation that made the 360-day screen tractable does not. The second is what the screen shows once that is understood. Six screened parameters cannot move a response inside the simulation: the four Role 4 length-of-stay modes, drawn after the run, and `p3_flat` and `pri3_dcs_rate`, which act only on Priority 3 casualties who are never evacuated from R1. Their $\mu^*$ is therefore a direct measure of the noise floor. On the R2E theatre queue, the primary response, `role4_los_p2_mode` ranks 17th and `p3_flat` 18th of 79, and none of the 16 parameters ranked above them clears the larger of the two by twice its own standard error, $\sigma / \sqrt{r}$. Across the 37 non-degenerate responses a median of 22 parameters lie above that floor at all (range 5 to 43). The decomposition, built on the leading cluster of the queue's ranking, inherits the same noise, which is consistent with the indices outside the unit interval and the orderings the separation test could not establish. A future screen would need common random numbers, seeded by trajectory for the Morris screen and by design row for the Sobol decomposition, with the design sized to the replication noise rather than to the compute available. Parameter influence is measured instead by the one-lever sweeps above, which leaves parameter interactions untested (README Further Development L39). The parameter bounds were also uneven: at least six parameters without a citation, among them `ot_hours`, `p1_k` and `p1_t_mid`, were screened over the narrower range reserved for citation-anchored values, which understates their uncertainty, but that would not have changed the conclusion above.

### The Results Document and the Seed-42 Verification

`docs/Results.md` reports every measurement of the replicated experiments without interpretation. Each of its tables, and each figure quoted in its prose, is a generated span between `<!-- GEN name -->` markers, rebuilt from the tracked evidence under `data/` by `R/results.R` through `Rscript scripts/render_results_tables.R --refresh-baseline`; a quoted figure is a copy of a cell of the table beside it. `tests/checks/check_results_tables.R` asserts that re-rendering reproduces the document exactly, that the builders and the cell reader are correct on hand-computed inputs, that the resolution and pathway tables are correct on hand-computed paired inputs, and that no figure or recommendation is typed outside a span. `tests/checks/check_planning_implications.R` asserts the same of `docs/Planning_Implications.md`, which quotes the tables as generated spans.

Its annex verifies one 360-day campaign at seed 42, written to `data/seed42/seed42_verification.csv` by `run.R` and tracked with the baseline set, so `tests/checks/check_baseline_reproduction.R` reproduces it byte for byte. It reports whether each arrival stream realises its configured expectation, whether the triage and damage control splits realise their configured shares, whether the strategic evacuation timeline closes and what load the surgical sections carry, and carries no interval because it is one run.

## Force Regeneration Under Reinforcement

<small>[Return to Top](#contents)</small>

This experiment is reported here rather than in the companion paper. It measures the force generation mechanism that drives casualty arrivals rather than the performance of the health system, so it informs the simulation's construction rather than a planning decision about the trauma system.

**Design.** 15 replications per row at `moderate_intensity` and 12 at `high_intensity`, each of 30 simulated days, with daily casualty volume averaged across replications and fitted with an ordinary least-squares trend against simulation day. The unreinforced rows set `force_regeneration.reinforcement.demand_interval_days` to 0, which disables the mechanism. The reinforced rows use a 7-day demand submission cycle, a 7-day fulfillment lag and the triangular fill distribution (`fill_min_frac = 0.2`, `fill_mode_frac = 0.85`, `fill_max_frac = 1.1`).

| Scenario | Reinforcement | Daily volume slope | p-value | First-week mean | Last-week mean |
|---|---|---|---|---|---|
| `moderate_intensity` (15 reps) | None | −0.018/day | 0.75 | 14.9 | 14.4 |
| `moderate_intensity` (15 reps) | 7-day demand cycle, 7-day lag | −0.103/day | 0.17 | 16.6 | 14.1 |
| `high_intensity` (12 reps) | None | −0.349/day | 0.0027 | 39.8 | 29.5 |
| `high_intensity` (12 reps) | 7-day demand cycle, 7-day lag | +0.030/day | 0.80 | 35.8 | 36.1 |

At `high_intensity` casualty rates daily volume falls significantly without reinforcement, declining 26% from the first week to the last, and the demand-cycle configuration removes that decline entirely, leaving a slope indistinguishable from flat. At `moderate_intensity` neither configuration shows a slope distinguishable from flat, that profile's casualty volume being too low for 30 days of attrition to deplete the force measurably.

The result matters to the designs above in one respect. Without reinforcement, casualty volume at high intensity is not stationary across a 30-day campaign, so a response averaged over the campaign carries a declining force behind it. The shipped default enables the 7-day demand cycle, which holds the force near establishment, and every experiment in this document runs under it, so the comparison of the two intensities is a comparison of campaigns fought with the force held near strength.

`force_regeneration.reinforcement` is entirely for the planner to set, and this project makes no attempt to balance it automatically against a scenario's attrition rate. The 7-day demand cycle with a 7-day lag illustrates the mechanism; it is not a recommended operational setting.

---

## Provenance

<small>[Return to Top](#contents)</small>

The seed-42 evidence set the results paper reports in its annex [[2]](#references) reproduces byte for byte in the project's pinned development container (`rocker/rstudio:4.4.2`, built from `.devcontainer/Dockerfile`) and in an unpinned R 4.3.3 sandbox, and `tests/checks/check_baseline_reproduction.R` re-checks the reproduction whenever the model changes. The replicated evidence sets and the sensitivity screens were most recently measured in the unpinned sandbox. Each tracked set's metadata records the commit it was produced from, and a re-run in the pinned container remains the standard before its figures are treated as canonical. A run outside the tracked sets, whether of `run.R` or of an experiment's script with `--config` naming a configuration saved from the console, records what it ran in a `run_manifest.json` beside its outputs, holding the configuration's SHA-256 hash, the command, the seed, the replication count, the horizon, the commit and the package versions, with a copy of the configuration; the tracked sets are exempt, since a manifest carrying the commit would change with every commit, and are described by this paper instead.

The tracked evidence was also verified independently of the code that produced it, at commit `572a2cd`. A separate script, sharing none of the project's builders, reducers or cell reader, recomputed every summary and paired-difference file from the per-replication rows it reduces. The 4,612 summary rows (means, counts and Student t intervals) and 646 paired rows (differences, intervals, p-values and Holm adjustments) agree with the tracked files to within $10^{-6}$. So do the replication counts of the resolution table, and the stability classification of 112 tracked series, reimplemented from the rule stated in [Classifying Stability](#classifying-stability). Replications drawn from five experiments at both intensities were re-run from their control seeds in the pinned container, a replication being recoverable from the control seed without its siblings. They covered a configuration lever, a scenario overlay, a priority split and an injected event stream, and each reproduced its tracked rows byte for byte, as did the 17 seed-42 images.

Four kinds of tracked evidence hold reductions only, so they can be confirmed by re-running but not by recomputation: the capacity sweep frontiers under `data/sweeps/`, which keep per-point means and intervals; the clearance and degraded-care tables under `data/time_series/`; the pooled calibration rates under `data/calibration/`; and the scenario casualty totals under `data/scenarios/`. None was re-run in the verification, so their agreement with the model rests on their protocol checks alone ([The Audit](#the-audit)).

The three result figures of the companion paper are rendered from the values in its own markdown tables by `scripts/render_paper_figures.R` rather than from a second copy of the data, so a figure cannot disagree with the table it illustrates.

The two campaign time series figures are rendered from `data/time_series/`, the tracked aggregated series the measurement wrote, by `scripts/render_time_series_figures.R` with no further model execution, so the figures and the percentages the companion paper quotes from them derive from one measurement. It is the series rather than the images that a re-run in the pinned container would need to confirm.

### The Cost of Reproducing the Evidence

The table records the wall-clock time each tracked evidence set took to write in the pinned container, on a four-core machine with 16 GB of memory, the host the Dev Container states it requires. The times are those of the most recent full re-run of the evidence; the four sets whose run in that round was interrupted were timed again on the same machine, and the theatre establishment, surgery and post-operative bed, R2B second theatre, surgical package, critical-care places, post-definitive share and forward evacuation delay sweeps were run on three cores. Writing every set takes about 263 core-hours, or about two and three-quarter days of wall clock on four cores, the high-intensity policy and sortie interval grids accounting for about a sixth of it. The sensitivity screens are excluded, being kept as the provenance of [Sensitivity Screens](#sensitivity-screens) rather than as evidence: the Morris cache took about 78 hours and the Sobol cache about 70 on four cores.

| Evidence set | Invocation | Shipped default (min) | `high_intensity` (min) | Cores | Core-hours |
|---|---|---|---|---|---|
| `data/seed42/` | `run.R --seed 42 --days 360 --iterations 1` | 2 (one replication) |  | 1 | 0.0 |
| `data/scenarios/` | `run_scenarios.R` | 50 (both intensities in one run) |  | 4 | 3.3 |
| `data/long_horizon/` | `run_long_horizon.R`, `render_long_horizon_warmup.R` | 28 (both intensities in one run) |  | 4 | 1.9 |
| `data/time_series/` | `render_time_series_figures.R --run` | 26 (both intensities in one run) |  | 4 | 1.7 |
| `data/policy/` (policy sweep; at high intensity crossed with the holding establishment) | `run_policy_sweep.R` | 58 | 322 | 4 | 25.4 |
| `data/policy/` (holding establishment) | `run_policy_sweep.R --policies 21 --hold-beds 30,45,60,90` | 46 | not run | 4 | 3.1 |
| `data/policy/` (moderate grid) | `run_policy_sweep.R --output-tag moderate_grid` | 90 | not run | 4 | 6.0 |
| `data/policy/` (sortie interval grid) | `run_policy_sweep.R --sortie-intervals 3,5,7` | not run | 218 | 4 | 14.5 |
| `data/policy/` (saturation release) | `run_saturation_sweep.R` | 81 | 155 | 4 | 15.7 |
| `data/surgical_teams/` | `run_surgical_team_sweep.R` | 58 | 111 | 4 | 11.3 |
| `data/icu_beds/` | `run_icu_bed_sweep.R` | 53 | 108 | 4 | 10.7 |
| `data/ot_beds/` | `run_ot_bed_sweep.R` | 51 | 121 | 3 | 8.6 |
| `data/post_op_capacity/` | `run_post_op_capacity_sweep.R` | not run | 224 | 3 | 11.2 |
| `data/r2b_theatre/` | `run_r2b_theatre_sweep.R` | 44 | 90 | 3 | 6.7 |
| `data/surgical_package/` | `run_surgical_package_sweep.R` | not run | 132 | 3 | 6.6 |
| `data/airlift_places/` | `run_airlift_places_sweep.R` | 82 | 182 | 3 | 13.2 |
| `data/triage_split/` | `run_triage_sweep.R` | 50 | 107 | 4 | 10.5 |
| `data/post_definitive/` | `run_post_definitive_sweep.R` | 58 | 122 | 3 | 9.0 |
| `data/evac_delay/` | `run_evac_delay_sweep.R` | 138 | 281 | 3 | 21.0 |
| `data/icu_gate/` | `run_icu_gate.R` | 15 | 29 | 4 | 3.0 |
| `data/hold_window/` | `run_hold_window.R` | 16 | 32 | 4 | 3.2 |
| `data/sweeps/` (forward holding) | `run_forward_hold_sweep.R` | 44 | 78 | 4 | 8.1 |
| `data/sweeps/` (holding threshold) | `run_hold_threshold_sweep.R` | 83 | 149 | 4 | 15.5 |
| `data/sweeps/` (transport fleet) | `run_transport_sweep.R` | 50 | 89 | 4 | 9.3 |
| `data/airlift/` (sweep) | `run_airlift_sweep.R` | 114 | 43 | 4 | 10.4 |
| `data/airlift/` (collapse) | `run_airlift_collapse.R` | 29 | 56 | 4 | 5.7 |
| `data/role4_demand/` | `run_role4_demand.R` | 65 (both intensities and the cancellation arm in one run) |  | 4 | 4.3 |
| `data/casualty_surge/` (stress test) | `run_casualty_surge.R` | 19 | 31 | 4 | 3.3 |
| `data/casualty_surge/` (event size) | `run_casualty_surge_size_sweep.R` | 90 | 134 | 4 | 14.9 |
| `data/calibration/` (anchor horizons) | `check_dow_calibration.R --write-csv` | 44 (both configurations in one run) |  | 4 | 2.9 |
| `data/calibration/` (360 days) | `check_dow_calibration.R --days 360 --reps 10` | 25 (both configurations in one run) |  | 4 | 1.6 |
| **Total** | | | | | **263** |

Every experiment runner saves each finished replication under `outputs/checkpoints/`, the transport fleet sweep each finished fleet-size point, and reads it back rather than re-running it, so an interruption costs only the work in flight. A saved replication is named by its index, seed and horizon, inside a directory named by a fingerprint of the configuration file's content and the model's code, so a run against another configuration or after a change to the model starts afresh rather than resuming; a baseline refresh and an exploratory run keep separate directories. `tests/checks/check_replication_checkpoint.R` asserts that a run resumed after an interruption writes what an uninterrupted run writes, and `tests/checks/check_checkpoint_fingerprint.R` that a resume cannot cross a change to the configuration or the code.

---

## Limitations of the Designs Recorded Here

<small>[Return to Top](#contents)</small>

Four limitations are properties of the designs rather than of the model, and each bounds what the companion paper can claim from the experiment it applies to.

**A comparison of two configurations is not a controlled comparison.** Changing any setting alters the sequence of random draws, so the two arms generate different casualty streams and cannot be matched campaign for campaign; their responses are uncorrelated within replication ([Pairing Arms on a Control Seed](#pairing-arms-on-a-control-seed)). The consequence is a loss of precision rather than a bias: the means remain correct and the intervals are wider than a matched design would give. The scenario comparison is unaffected, its arms differing by design rather than by a small perturbation.

**Every design runs at one control seed.** A control seed determines the whole set of per-replication seeds, so a measurement at 30 replications is one draw from the distribution of 30-replication measurements, and its interval, not the point estimate alone, is what describes it. The calibration check pools three independent measurements for that reason; every other design reports the one measurement its control seed gives.

**Few designs run the shipped default configuration alone.** Every lever sweep except the Role 4 cancellation arm is repeated under `high_intensity`, the evacuation policy and R2E holding establishment sweeps through the [policy by establishment grid](#high-intensity-policy-by-establishment-grid) that crosses them. That arm uses the default alone, so it does not establish that its result survives at the higher casualty intensity.

**Parameter interactions are untested.** The sensitivity screens were set aside (see [Sensitivity Screens](#sensitivity-screens)), and a one-lever sweep cannot detect an effect that appears only when two parameters move together, so no design recorded here tests interactions, and an informed estimate that no sweep varies may move a finding without any design showing it. README Further Development L39 records what would close the gap.

Beyond these, the simulation is verified rather than validated: it behaves as its specification describes, which is a separate question from whether that specification represents the real trauma system well [[16]](#references). No design recorded here addresses that question, and none can.

---

## Conclusion

<small>[Return to Top](#contents)</small>

This document records the experimental design of every replicated experiment this project has run and the statistical basis of every interval reported from them. Independence between replications is established by construction, a replication being a pure function of a distinct seed, and each property the framework depends on is asserted by a regression check that runs on every pull request. Four interval methods are used, each on the kind of response it suits and each named where its figures are reported, and a paired difference is read as resolved only where it survives Holm's adjustment across the comparisons of its experiment. No warm-up period is discarded from any observation window, the model being a terminating simulation of a campaign that genuinely starts empty. Queue and occupancy are measured on the pool as a whole over the campaign's closing window, so that a figure from one experiment can be set beside a figure from another.

The replication counts the experiments use follow from the spread of the responses they measure. At the sustained horizon 30 replications determine a queue well and the treated-cohort died-of-wounds rate to about a tenth of a percentage point at the moderate casualty intensity, and the counts a finer resolution would require are stated above so that any effect reported as unresolved can be costed before it is re-run. The protocol matrix states for each experiment the configuration, horizon, pairing and estimator that determine whether two of them can be compared. Two further constraints bound what the designs support: no comparison of two configurations is controlled, the arms sharing seeds but not casualty streams, and each measurement is taken at a single control seed.

A reader who wants to reproduce a result in the companion paper has the replication count, the horizon, the control seed, the parameter overrides and the invocation for it here. A reader who wants to extend one has the reason the present design stops where it does.

---

## References

<small>[Return to Top](#contents)</small>

<!-- REFERENCES START -->

[1] Battlefield Casualty Handling project. (2026). *Surgical Hours Before Operating Theatres: Sizing the Land-Based Trauma System for Large Scale Combat Operations*. Retrieved 03 Oct 26, from https://github.com/natosys/Battlefield-Casualty-Handling/blob/main/docs/Planning_Implications.md

[2] Battlefield Casualty Handling project. (2026). *Measured Results of a Replicated Simulation of the Land-Based Trauma System*. Retrieved 02 Oct 26, from https://github.com/natosys/Battlefield-Casualty-Handling/blob/main/docs/Results.md

[3] Battlefield Casualty Handling project. (2026). *Battlefield Casualty Handling*. Retrieved 07 Sep 26, from https://github.com/natosys/Battlefield-Casualty-Handling/blob/main/README.md

[4] Ucar, I., Smeets, B., & Azcorra, A. (2019). simmer: Discrete-Event Simulation for R. *Journal of Statistical Software*, *90*(2), 1–30. Retrieved 27 Aug 26, from https://doi.org/10.18637/jss.v090.i02

[5] Karl, A., Eubank, R., Milovanovic, J., Reiser, M., & Young, D. (2014). Using RngStreams for parallel random number generation in C++ and R. *Computational Statistics*, *29*(5), 1301–1320. Open-access preprint retrieved 26 Jun 26, from https://arxiv.org/abs/1403.7645

[6] R Core Team. (2024). *RNGstreams: Implementation of Pierre L'Ecuyer's RngStreams*. R documentation, package parallel. Retrieved 26 Jun 26, from https://stat.ethz.ch/R-manual/R-patched/library/parallel/html/RngStream.html

[7] Rossetti, M. D. (2023). *Simulation Modeling using the Kotlin Simulation Library (KSL)*, §9.2.2: Antithetic Variates (AV). Retrieved 26 Jun 26, from https://rossetti.github.io/KSLBook/09-Chapter9.html#antithetic-variates-av

[8] Law, A. M. (2020). Statistical analysis of simulation output data: the practical state of the art. In K.-H. Bae et al. (Eds.), *Proceedings of the 2020 Winter Simulation Conference* (pp. 1117–1127). IEEE. Retrieved 27 Aug 26, from https://informs-sim.org/wsc20papers/134.pdf

[9] Aickin, M., & Gensler, H. (1996). Adjusting for multiple testing when reporting research results: the Bonferroni vs Holm methods. *American Journal of Public Health*, *86*(5), 726–728. Retrieved 28 Oct 26, from https://pmc.ncbi.nlm.nih.gov/articles/PMC1380484/

[10] Rossetti, M. D. (2023). *Simulation Modeling using the Kotlin Simulation Library (KSL)*, §9.2.1: Common Random Numbers (CRN). Retrieved 28 Oct 26, from https://rossetti.github.io/KSLBook/09-Chapter9.html#common-random-numbers-crn

[11] Rossetti, M. D. (2021). *Simulation Modeling and Arena* (3rd and Open Text ed.), Chapter 5: Statistical Analysis for Infinite Horizon Simulation Models. Retrieved 27 Aug 26, from https://rossetti.github.io/RossettiArenaBook/05-Chapter5.html

[12] Blood, C. G., Zouris, J. M., & Rotblatt, D. (1997). *Using the Ground Forces Casualty Forecasting System (FORECAS) to Project Casualty Sustainment* (NHRC Report No. 97-39). Naval Health Research Center. Retrieved 21 Oct 26, from https://archive.org/details/DTIC_ADA339487

[13] Lewis, P. A. W., & Shedler, G. S. (1979). Simulation of nonhomogeneous Poisson processes by thinning. *Naval Research Logistics Quarterly*, *26*(3), 403–413. Naval Postgraduate School Calhoun repository. Retrieved 13 Aug 26, from https://calhoun.nps.edu/handle/10945/63159

[14] Morris, M. D. (1991). Factorial sampling plans for preliminary computational experiments. *Technometrics*, *33*(2), 161–174. Retrieved 11 Jul 26, from https://www.stat.cmu.edu/technometrics/90-00/vol-33-02/v3302161.pdf

[15] Puy, A., Becker, W., Lo Piano, S., & Saltelli, A. (2022). A comprehensive comparison of total-order estimators for global sensitivity analysis. *International Journal for Uncertainty Quantification*, *12*(2), 1–18. Retrieved 21 Oct 26, from https://arxiv.org/abs/2009.01147

[16] Sargent, R. G. (2010). Verification and validation of simulation models. In *Proceedings of the 2010 Winter Simulation Conference* (pp. 166–183). IEEE. Retrieved 27 Aug 26, from https://www.informs-sim.org/wsc10papers/016.pdf

<!-- REFERENCES END -->
