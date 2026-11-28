##############################################################################
## R/dcs_rate_sweep.R                                                       ##
## The damage control rate, across replications                             ##
##############################################################################
#
# Each operated casualty is assigned staged damage control or single-stage
# surgery at a rate keyed to triage priority (`vars.r1.other.pri1_dcs_rate`,
# `pri2_dcs_rate`, `pri3_dcs_rate`), informed estimates anchored on a civilian
# series and uplifted for a combat cohort (README Core Trajectory). Damage
# control costs a second theatre episode and a second intensive care episode,
# so the rate sets how much of the R2E theatres and beds each operated
# casualty consumes. This module measures what the rate does to the trauma
# system: the three rates scaled together by zero (single-stage surgery only),
# a half (about the civilian share) and one (shipped), and every rate set to one
# (all damage control), the ratio across priorities held at the shipped value
# so that the arms differ in scale and not in shape.
#
# The died-of-wounds model is held at its shipped values: any operation moves
# a casualty into the same post-operative care state, so the sweep measures the
# theatre and intensive care demand the pathway creates and its consequences,
# not a different risk attached to either pathway.
#
# Each replication is reduced to one row of scalar responses and a daily series
# of the R2E pools inside the forked worker that produced it, on the arrangement
# R/evac_delay_sweep.R uses: the responses are reduce_triage_replication()'s,
# with the realised damage control share and the R2E second operations. The
# shipped arm is the triage share sweep's shipped arm under the same seed and
# reproduces its replications.
#
# Arms are paired on one control seed each, though not on one casualty stream: a
# scaled rate takes a draw for every operated casualty and so moves every later
# draw, while a rate of zero or one takes none. The pairing removes only the
# variance the shared parent seed carries.
#
# Depends on R/analysis.R, R/policy_sweep.R, R/hold_window.R, R/long_horizon.R,
# R/airlift.R, R/surgical_team_sweep.R, R/icu_bed_sweep.R and R/triage_sweep.R;
# source those first.

#' Replications per arm
DCS_RATE_SWEEP_REPLICATIONS <- 30L

#' Campaign length in days each replication runs for
DCS_RATE_SWEEP_DAYS <- 360L

#' Control seed every arm is set to before it runs
DCS_RATE_SWEEP_SEED <- 42L

#' Closing window the queue and occupancy responses are measured over, in days
DCS_RATE_SWEEP_WINDOW_DAYS <- 90L

#' The damage control rate keys, one per triage priority
DCS_RATE_KEYS <- sprintf("pri%d_dcs_rate", 1:3)

#' The arms swept
#'
#' @details `scale` multiplies every priority's shipped rate; NA sets every rate
#'   to one, all damage control. Zero is single-stage surgery only, the practice
#'   before damage control surgery and the lower bound; a half brings the
#'   realised share near the civilian series' 24% the shipped rates are anchored
#'   on; one is the shipped configuration.
DCS_RATE_SWEEP_ARMS <- data.frame(
  arm = c("Single-stage only", "Half the shipped rates", "Shipped", "All damage control"),
  stem = c("x000", "x050", "x100", "all"),
  scale = c(0, 0.5, 1, NA),
  stringsAsFactors = FALSE
)

#' Arm the paired differences are measured against
DCS_RATE_SWEEP_BASELINE_ARM <- "Shipped"

#' Responses the paired comparison against the shipped rates reports
DCS_RATE_SWEEP_PAIRED_RESPONSES <- c(
  "dcs_share", "r2e_second_surgeries", "total_dow", "treated_dow_rate",
  "first_incision_hours", "theatre_mean_queue", "overflow_r2e_post_op", "hold_mean_queue",
  "icu_occupancy", "total_rtd"
)

#' Half-width each paired response is sized against, in its own units
#'
#' @details As the triage sweep chooses them: a percentage point on a share or
#'   occupancy, ten operations, one death, a tenth of a percentage point on a
#'   mortality rate, an hour to first incision, one casualty in a queue or
#'   census and ten returns to duty.
DCS_RATE_SWEEP_HALF_WIDTHS <- c(
  dcs_share = 0.01, r2e_second_surgeries = 10, total_dow = 1, treated_dow_rate = 0.001,
  first_incision_hours = 1, theatre_mean_queue = 1, overflow_r2e_post_op = 1,
  hold_mean_queue = 1, icu_occupancy = 0.01, total_rtd = 10
)

#' Set the damage control rates on a described configuration
#'
#' @param described Configuration as `build_environment()` returns it.
#' @param scale Factor on every priority's rate, at least zero; NA sets every
#'   rate to one.
#' @return The configuration with the rates set, each capped at one.
#'
#' @details Fails rather than returning the configuration unchanged where any
#'   rate cannot be found, so a sweep cannot silently measure the shipped rates
#'   at every arm, and fails on a scale that is not a single number of at least
#'   zero. The rates are variables rather than counts in `elms`, so they are set
#'   on the described form, as set_priority_split() sets the triage split.
set_dcs_scale <- function(described, scale) {
  if (!(length(scale) == 1L && (is.na(scale) ||
                                  (is.numeric(scale) && is.finite(scale) && scale >= 0)))) {
    stop("scale must be a single number of at least 0, or NA for all damage control, found '",
         paste(format(scale), collapse = ", "), "'", call. = FALSE)
  }
  for (k in DCS_RATE_KEYS) {
    rate <- described$vars$r1$other[[k]]
    if (is.null(rate)) {
      stop("no damage control rate found at vars.r1.other.", k, ", so the rate cannot be swept",
           call. = FALSE)
    }
    described$vars$r1$other[[k]] <- if (is.na(scale)) 1 else min(1, rate * scale)
  }
  described
}

#' Enter a scenario's configuration with the damage control rates overridden
#'
#' @param json_data Parsed env_data.json.
#' @param scenario Scenario profile to resolve.
#' @param scale Factor on the shipped rates, or NA for all damage control.
#' @return Invisibly, the described configuration that was applied.
apply_dcs_rate_setting <- function(json_data, scenario, scale) {
  described <- build_environment(resolve_scenario(json_data, scenario))
  described <- set_dcs_scale(described, scale)
  assign("env_data", described, envir = globalenv())
  assign("day_min", DAY_MIN, envir = globalenv())
  assign("counts", sapply(described$elms, length), envir = globalenv())
  invisible(described)
}

#' Realised damage control share and R2E second operations of one replication
#'
#' @param attributes Attribute-monitor rows of one replication.
#' @return A one-row data frame of `dcs_share`, the share of casualties assigned
#'   a surgical pathway who were assigned damage control, NA where none was,
#'   and `r2e_second_surgeries`, the casualties who began a second R2E operation.
dcs_pathway_counts <- function(attributes) {
  path <- attributes[attributes$key == "dcs_pathway" & !is.na(attributes$value), ]
  path <- path[order(path$time), ]
  last <- tapply(path$value, path$name, function(v) v[length(v)])
  data.frame(
    dcs_share = if (length(last) == 0L) NA_real_ else mean(last == 1),
    r2e_second_surgeries = length(unique(attributes$name[attributes$key == "r2e_surgery_2_start"]))
  )
}

#' Reduce one replication to the damage control sweep's responses
#'
#' @param env Wrapped simmer environment for one replication.
#' @param n_days Campaign length in days.
#' @param seed The replication's own seed, for the Role 4 census.
#' @param window_days Closing window the queue and occupancy are measured over.
#' @return reduce_triage_replication()'s `row`, with dcs_pathway_counts()
#'   appended, and its `series`.
reduce_dcs_rate_replication <- function(env, n_days, seed,
                                        window_days = DCS_RATE_SWEEP_WINDOW_DAYS) {
  out <- reduce_triage_replication(env, n_days, seed, window_days)
  out$row <- cbind(out$row, dcs_pathway_counts(simmer::get_mon_attributes(env)))
  out
}

#' Measure the damage control sweep's responses across replications at one arm
#'
#' @param n_iterations Replications to run (default DCS_RATE_SWEEP_REPLICATIONS).
#' @param n_days Campaign length in days (default DCS_RATE_SWEEP_DAYS).
#' @param window_days Closing window for the queue and occupancy responses.
#' @param max_cores Cap on concurrent forks, or NULL for the machine's cores.
#' @param checkpoint_dir Directory each finished replication is saved to and
#'   read back from, or NULL for none (checkpoint_replication()).
#' @return A list of `rows`, one row per replication, and `series`, the daily
#'   series of every replication bound together with a `replication` column.
#'
#' @details Seeds are drawn as `run_replications()` draws them, from the
#'   caller's control seed under the caller's generator kind, and the caller's
#'   stream is restored on exit. The caller applies the arm's configuration first
#'   (apply_dcs_rate_setting()); this function measures whatever is in force.
run_dcs_rate_measurement <- function(n_iterations = DCS_RATE_SWEEP_REPLICATIONS,
                                     n_days = DCS_RATE_SWEEP_DAYS,
                                     window_days = DCS_RATE_SWEEP_WINDOW_DAYS,
                                     max_cores = NULL, checkpoint_dir = NULL) {
  rng_state <- capture_rng_state()
  on.exit(restore_rng_state(rng_state), add = TRUE)

  rep_seeds <- sample.int(.Machine$integer.max, n_iterations)
  RNGkind("L'Ecuyer-CMRG")

  #' Run one replication and return its reduced responses alone
  #'
  #' @param i Index of the replication, into `rep_seeds`.
  #' @return The replication's row and series, each carrying its index.
  worker <- function(i) {
    #' Run and reduce the replication
    #'
    #' @return The replication's row and series, each carrying its index.
    compute <- function() {
      env <- run_once(n_days, seed = rep_seeds[i], write_files = FALSE)
      out <- reduce_dcs_rate_replication(env, n_days, rep_seeds[i], window_days)
      out$row$replication <- i
      out$series$replication <- i
      out
    }
    checkpoint_replication(compute, checkpoint_dir, i, rep_seeds[i], n_days)
  }

  dispatched <- dispatch_replications(worker, n_iterations, max_cores)
  usable <- vapply(dispatched, function(x) is.list(x) && !is.null(x$row), logical(1))
  if (!all(usable)) {
    stop(sprintf("%d of %d replications did not complete", sum(!usable), n_iterations),
         call. = FALSE)
  }
  list(rows = do.call(rbind, lapply(dispatched, `[[`, "row")),
       series = do.call(rbind, lapply(dispatched, `[[`, "series")))
}

#' Classify each pool's queue at every arm and read its shortfall per day
#'
#' @param series Daily series of every arm in long form, carrying `arm`,
#'   `replication`, `day`, `series`, `subject` and `value`.
#' @param block_days Block length in days (default LONG_HORIZON_BLOCK_DAYS).
#' @return One row per arm and pool, surgical_stability()'s columns with the
#'   pool named.
dcs_rate_stability <- function(series, block_days = LONG_HORIZON_BLOCK_DAYS) {
  pools <- TRIAGE_SWEEP_POOLS[TRIAGE_SWEEP_POOLS %in% series$subject]
  do.call(rbind, lapply(pools, function(p) {
    st <- surgical_stability(series, block_days, pool = p)
    st$pool <- p
    st
  }))
}
