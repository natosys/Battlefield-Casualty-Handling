#!/usr/bin/env Rscript
##############################################################################
## tests/checks/check_dcs_rate_sweep.R                                      ##
## Regression check: the damage control rate sweep sets the rates it names, ##
## and its protocol, evidence and published section agree                   ##
##############################################################################
#
# Usage:
#   Rscript tests/checks/check_dcs_rate_sweep.R
#
# Exits 0 when every check passes, 1 otherwise.
#
# Why this check exists. The sweep scales the three damage control rates
# together to measure how far the R2E theatre and intensive care demand the
# staged pathway creates moves the trauma system. It means that only if each arm
# sets the rates it names and leaves the configuration otherwise as shipped, if
# the setter fails rather than leaving the shipped rates in force, if the
# realised share follows the rates, and if the tracked evidence is the
# documented protocol.
#
# What this asserts:
#
#   1. Every protocol parameter in R/dcs_rate_sweep.R equals the value
#      docs/Methods.md documents in a marker comment.
#   2. The setter scales every priority's rate by the arm's factor, capped at
#      one, sets every rate to one for the all damage control arm, leaves every
#      other variable and element as it was, and refuses a scale it cannot apply
#      and a configuration without a rate.
#   3. Each tracked evidence set, the shipped configuration's and the
#      high-intensity profile's, carries every arm at the documented replication
#      count numbered from one, with the summary the reduction of the
#      replications beside it.
#   4. In the evidence, the realised damage control share is zero with
#      single-stage surgery only, one with all damage control, and rises across
#      the arms, and the R2E second operations are zero without damage control.
#   5. The shipped arm reproduces the shipped configuration: replication by
#      replication it equals the triage share sweep's shipped arm, run on the
#      same protocol and control seed.
#   6. Results.md prints the sweep's tables for both intensities as generated
#      spans.

suppressPackageStartupMessages({
  library(simmer)
  library(simmer.bricks)
  library(triangle)
  library(dplyr)
})

source("R/environment.R")
source("R/trajectories.R")
source("R/replication.R")
source("R/scenario.R")
source("R/analysis.R")
source("R/long_horizon.R")
source("R/policy_sweep.R")
source("R/hold_window.R")
source("R/airlift.R")
source("R/surgical_team_sweep.R")
source("R/icu_bed_sweep.R")
source("R/triage_sweep.R")
source("R/dcs_rate_sweep.R")

state <- new.env(parent = emptyenv())
state$failures <- character(0)

#' Record a failure, deferring the non-zero exit to the end of the run
#'
#' @param ... sprintf() format string and its arguments.
#' @return Invisibly, the accumulated failure vector.
fail <- function(...) state$failures <- c(state$failures, sprintf(...))

#' Print one PASS or FAIL line, recording a failure
#'
#' @param ok TRUE when the assertion held.
#' @param fmt sprintf() format string describing the assertion.
#' @param ... Arguments to `fmt`.
#' @return Invisible NULL.
#'
#' @details Anything other than TRUE is a failure, NA included.
report <- function(ok, fmt, ...) {
  msg <- sprintf(fmt, ...)
  passed <- isTRUE(ok)
  cat(sprintf("[%s] %s\n", if (passed) "PASS" else "FAIL", msg))
  if (!passed) fail("%s", msg)
  invisible(NULL)
}

#' The methods paper, which documents the sweep's design
METHODS_PATH <- file.path("docs", "Methods.md")

#' The results paper, which prints the sweep's tables
PAPER_PATH <- file.path("docs", "Results.md")

#' Directory of the tracked evidence set
EVIDENCE_DIR <- file.path("data", "dcs_rate")

#' Directory of the triage share sweep, whose shipped arm the shipped arm must reproduce
TRIAGE_EVIDENCE_DIR <- file.path("data", "triage_split")

#' Scenario suffixes of the two tracked evidence sets
SUFFIXES <- c(moderate = "", high = "_high_intensity")

#' Tolerance on a comparison of two computed reals
TOL <- 1e-8

#' Responses the shipped arm must share with the triage sweep's shipped arm
SHARED_RESPONSES <- c("total_dow", "total_rtd", "theatre_mean_queue", "hold_mean_queue",
                      "icu_occupancy", "overflow_r2e_post_op", "overflow_r2e_staging",
                      "first_incision_hours", "diverted_offshift", "treated_dow_rate",
                      "role4_peak_icu")

#' Generated spans Results.md must carry for the sweep
SPANS <- c("dcs_rate", "dcs_rate_high", "dcs_rate_paired", "dcs_rate_paired_high")

# ── 1. The code's parameters are the ones the methods paper documents ───────

cat("\n-- the protocol's parameters match the methods paper --\n")

methods_text <- paste(readLines(METHODS_PATH, warn = FALSE), collapse = "\n")

#' Read one protocol parameter the methods paper states in a marker
#'
#' @param name Marker name, as it appears after "DCS_RATE ".
#' @return The marker's value as a character string, or NA where absent.
marker <- function(name) {
  pattern <- sprintf("<!-- DCS_RATE %s=[^>]+ -->", name)
  m <- regmatches(methods_text, regexpr(pattern, methods_text))
  if (length(m) == 0) return(NA_character_)
  sub("^<!-- DCS_RATE [^=]+=(.*) -->$", "\\1", m)
}

protocol <- list(
  replications = DCS_RATE_SWEEP_REPLICATIONS, days = DCS_RATE_SWEEP_DAYS,
  seed = DCS_RATE_SWEEP_SEED, window_days = DCS_RATE_SWEEP_WINDOW_DAYS,
  baseline = DCS_RATE_SWEEP_BASELINE_ARM,
  scales = paste(ifelse(is.na(DCS_RATE_SWEEP_ARMS$scale), "all",
                        format(DCS_RATE_SWEEP_ARMS$scale)), collapse = ";")
)
for (name in names(protocol)) {
  report(identical(marker(name), as.character(protocol[[name]])),
         "%s: code '%s', methods paper '%s'", name, protocol[[name]], marker(name))
}

# ── 2. The setter sets the rates it names and nothing else ──────────────────

cat("\n-- the setter scales the rates and refuses what it cannot apply --\n")

json_data <- jsonlite::fromJSON("env_data.json", simplifyVector = FALSE)
described <- build_environment(resolve_scenario(json_data, "default"))
shipped <- vapply(DCS_RATE_KEYS, function(k) as.numeric(described$vars$r1$other[[k]]),
                  numeric(1))

#' A described configuration with the damage control rates removed
#'
#' @param x Described configuration.
#' @return The configuration without the three rates.
strip <- function(x) {
  for (k in DCS_RATE_KEYS) x$vars$r1$other[[k]] <- NULL
  x
}

for (i in seq_len(nrow(DCS_RATE_SWEEP_ARMS))) {
  arm <- DCS_RATE_SWEEP_ARMS[i, ]
  set <- set_dcs_scale(described, arm$scale)
  got <- vapply(DCS_RATE_KEYS, function(k) as.numeric(set$vars$r1$other[[k]]), numeric(1))
  want <- if (is.na(arm$scale)) rep(1, 3) else pmin(1, shipped * arm$scale)
  report(isTRUE(all.equal(unname(got), unname(want))), "%s: rates %s", arm$arm,
         paste(format(got), collapse = "/"))
  report(identical(strip(set), strip(described)),
         "%s: every other variable and every element is as shipped", arm$arm)
}
report(isTRUE(all.equal(unname(vapply(DCS_RATE_KEYS, function(k) {
  as.numeric(set_dcs_scale(described, 4)$vars$r1$other[[k]])
}, numeric(1))), pmin(1, unname(shipped) * 4))),
"a scale taking a rate past one caps it at one")
for (bad in list(-1, Inf, c(0.5, 1), "1")) {
  report(inherits(try(set_dcs_scale(described, bad), silent = TRUE), "try-error"),
         "a scale of '%s' is rejected", paste(format(bad), collapse = ","))
}
no_rate <- described
no_rate$vars$r1$other$pri2_dcs_rate <- NULL
report(inherits(try(set_dcs_scale(no_rate, 0.5), silent = TRUE), "try-error"),
       "a configuration without a damage control rate is rejected, not left unchanged")

# ── 3 to 5. The tracked evidence sets are that experiment ───────────────────

cat("\n-- the tracked evidence sets carry the documented design --\n")

#' Read one tracked file of a sweep
#'
#' @param stem File stem without the scenario suffix or extension.
#' @param suffix Scenario suffix.
#' @param dir Evidence directory (default the damage control sweep's).
#' @return The data frame, or NULL where the file is absent.
read_sweep <- function(stem, suffix, dir = EVIDENCE_DIR) {
  path <- file.path(dir, paste0(stem, suffix, ".csv"))
  if (!file.exists(path)) return(NULL)
  read.csv(path, stringsAsFactors = FALSE)
}

#' Mean of one response at every arm, in DCS_RATE_SWEEP_ARMS order
#'
#' @param rows Per-replication responses of every arm.
#' @param response Response name.
#' @return A numeric vector, one mean per arm.
arm_means <- function(rows, response) {
  vapply(DCS_RATE_SWEEP_ARMS$arm, function(a) mean(rows[[response]][rows$arm == a],
                                                    na.rm = TRUE), numeric(1))
}

for (label in names(SUFFIXES)) {
  suffix <- SUFFIXES[[label]]
  rows <- read_sweep("dcs_rate_sweep_replications", suffix)
  summ <- read_sweep("dcs_rate_sweep_summary", suffix)
  present <- !is.null(rows) && !is.null(summ) &&
    !is.null(read_sweep("dcs_rate_sweep_paired", suffix)) &&
    !is.null(read_sweep("dcs_rate_sweep_stability", suffix))
  report(present, "%s: every tracked file is present", label)
  if (!present) next

  for (a in DCS_RATE_SWEEP_ARMS$arm) {
    report(identical(sort(as.integer(rows$replication[rows$arm == a])),
                     seq_len(DCS_RATE_SWEEP_REPLICATIONS)),
           "%s, %s: %d replications numbered from one", label, a, DCS_RATE_SWEEP_REPLICATIONS)
  }
  rebuilt <- vapply(DCS_RATE_SWEEP_ARMS$arm, function(a) {
    s <- summ$mean[summ$arm == a & summ$response == "treated_dow_rate"]
    isTRUE(all.equal(s, mean(rows$treated_dow_rate[rows$arm == a], na.rm = TRUE),
                     tolerance = TOL))
  }, logical(1))
  report(all(rebuilt), "%s: the summary is the reduction of the replications", label)

  share <- arm_means(rows, "dcs_share")
  report(isTRUE(all.equal(unname(share[c(1, 4)]), c(0, 1))) && !is.unsorted(share),
         "%s: the realised damage control share is 0 without and 1 with every rate at one, %s",
         label, paste(sprintf("%.3f", share), collapse = ", "))
  report(all(rows$r2e_second_surgeries[rows$arm == DCS_RATE_SWEEP_ARMS$arm[1]] == 0),
         "%s: no R2E second operation is performed without damage control", label)

  triage <- read_sweep("triage_sweep_replications", suffix, TRIAGE_EVIDENCE_DIR)
  if (is.null(triage)) {
    report(FALSE, "%s: the triage share sweep to compare against is tracked", label)
    next
  }
  mine <- rows[rows$arm == DCS_RATE_SWEEP_BASELINE_ARM, ]
  mine <- mine[order(mine$replication), SHARED_RESPONSES]
  theirs <- triage[triage$arm == TRIAGE_SWEEP_BASELINE_ARM, ]
  theirs <- theirs[order(theirs$replication), SHARED_RESPONSES]
  cols_agree <- vapply(SHARED_RESPONSES, function(cl) {
    isTRUE(all.equal(mine[[cl]], theirs[[cl]], tolerance = TOL, check.attributes = FALSE))
  }, logical(1))
  report(nrow(mine) == nrow(theirs) && all(cols_agree),
         paste("%s: the shipped arm equals the triage sweep's shipped arm,",
               "replication by replication, on %d responses"), label, length(SHARED_RESPONSES))
}

# ── 6. The published section prints the sweep's tables ──────────────────────

cat("\n-- the results paper prints the sweep's tables --\n")

paper <- paste(readLines(PAPER_PATH, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
for (name in SPANS) {
  report(grepl(sprintf("<!-- GEN %s -->", name), paper, fixed = TRUE),
         "Results.md carries the generated span %s", name)
}

if (length(state$failures) > 0L) {
  cat(sprintf("\n%d check(s) FAILED:\n", length(state$failures)))
  for (f in state$failures) cat("  - ", f, "\n", sep = "")
  quit(status = 1L)
}
cat(paste("\nThe damage control rate sweep sets the rates it names, and its protocol,",
          "evidence and published section agree.\n"))
quit(status = 0L)
