##############################################################################
## R/results.R                                                              ##
## Result tables generated from the tracked evidence sets                   ##
##############################################################################
#
# docs/Results.md reports what the model measured and nothing else, so every
# number in it must come from a tracked file rather than from a sentence
# somebody typed. This module is how that is guaranteed. A generated span in
# the document is a pair of HTML comments around its content,
#
#   <!-- GEN name -->
#   ...table or value...
#   <!-- /GEN -->
#
# and `render_results()` replaces the content of every span with what the
# builder registered under `name` produces from the tracked data. Two kinds of
# name exist: a table name, whose builder returns the lines of a markdown
# table, and a cell reference of the form `cell:<table>|<row>|<column>|<part>`,
# which reads one cell back out of a generated table so that a figure quoted in
# a sentence is always a copy of the table cell beside it. Base R only, so a
# regression check can source it without loading simmer or running the model.

#' Minutes per simulated day, from the single definition
if (!exists("DAY_MIN")) source(file.path("R", "constants.R"))

#' Directory the tracked evidence sets are read from
RESULTS_DATA_DIR <- "data"

#' Opening and closing marker of a generated span
#'
#' @details A span is replaced wholesale on render, so nothing a person types
#'   between the two markers survives; that is the point of the markers.
RESULTS_SPAN_PATTERN <- "(?s)<!-- GEN (.+?) -->(.*?)<!-- /GEN -->"

#' Format a number with a fixed number of decimals
#'
#' @param x A numeric vector.
#' @param dp Decimal places.
#' @param big Whether to group thousands with a comma.
#' @param plus Whether to print a leading plus sign on a non-negative value.
#' @return A character vector, with a true minus sign (U+2212) for negatives.
res_num <- function(x, dp = 2L, big = FALSE, plus = FALSE) {
  out <- formatC(x, format = "f", digits = dp, big.mark = if (big) "," else "")
  out <- sub("^-", "−", out)
  if (plus) out <- ifelse(x >= 0, paste0("+", out), out)
  out
}

#' Format a mean with its 95% interval as the paper prints it
#'
#' @param m,lo,hi Mean and interval bounds.
#' @param dp Decimal places.
#' @param scale Multiplier applied to all three, 100 for a percentage.
#' @param big Whether to group thousands.
#' @param floor0 Whether to clamp the lower bound at zero.
#' @param unit Suffix placed after each figure, such as `%`.
#' @return The cell text `m [lo, hi]`.
res_ci <- function(m, lo, hi, dp = 2L, scale = 1, big = FALSE, floor0 = FALSE, unit = "") {
  lo <- lo * scale
  if (floor0) lo <- max(lo, 0)
  sprintf("%s%s [%s%s, %s%s]", res_num(m * scale, dp, big), unit, res_num(lo, dp, big), unit,
          res_num(hi * scale, dp, big), unit)
}

#' Read one tracked evidence file
#'
#' @param path Path under the data directory.
#' @param data_dir The data directory.
#' @return A data frame.
res_read <- function(path, data_dir = RESULTS_DATA_DIR) {
  full <- file.path(data_dir, path)
  if (!file.exists(full)) stop(sprintf("evidence file %s does not exist", full), call. = FALSE)
  read.csv(full, stringsAsFactors = FALSE)
}

#' File name of an evidence file under a scenario's suffix
#'
#' @param stem The path without the suffix or the extension.
#' @param suffix The scenario suffix, `""` for the shipped configuration or
#'   `"_high_intensity"` for the high-intensity evidence set.
#' @return The path `<stem><suffix>.csv`.
res_file <- function(stem, suffix = "") paste0(stem, suffix, ".csv")

#' One row of a long-format summary
#'
#' @param d A summary with a `response` column.
#' @param response Response key.
#' @param ... Named column values selecting the row, such as `policy_days = 21`.
#' @return The single matching row.
res_row <- function(d, response, ...) {
  keep <- d$response == response
  for (nm in names(list(...))) {
    v <- list(...)[[nm]]
    keep <- keep & !is.na(d[[nm]]) & abs(d[[nm]] - v) < 1e-9
  }
  hit <- d[keep, ]
  if (nrow(hit) != 1L) {
    stop(sprintf("expected one '%s' row for %s, found %d", response,
                 paste(names(list(...)), unlist(list(...)), sep = "=", collapse = ", "),
                 nrow(hit)), call. = FALSE)
  }
  hit
}

#' Build a markdown table from a header and rows of cells
#'
#' @param header Character vector of column headings.
#' @param rows A list of character vectors, one per row.
#' @param rule The rule row style, `"short"` for `|---|` or `"spaced"` for `| --- |`.
#' @return The table as a character vector of lines.
res_table <- function(header, rows, rule = "short") {
  bar <- if (rule == "short") rep("---", length(header)) else rep(" --- ", length(header))
  c(paste0("| ", paste(header, collapse = " | "), " |"),
    paste0("|", paste(bar, collapse = "|"), "|"),
    vapply(rows, function(r) paste0("| ", paste(r, collapse = " | "), " |"), character(1)))
}

#' A stability classification in the stability table's words
#'
#' @param r One row of a stability file, carrying `stability`, `late_mean`,
#'   `drift_per_block`, `first` and `last`.
#' @return "converged at" the late level, or the drift per block and the first
#'   and last block means in bold where the response drifts.
#'
#' @details One formatter for every table that prints a classification, so the
#'   sustained-operations table and the sweeps cannot word one verdict two ways.
res_stability_cell <- function(r) {
  if (r$stability == "drifting") {
    sprintf("**drifting, %+.1f%%/block**, %s to %s", 100 * r$drift_per_block,
            formatC(r$first, format = "f", digits = 1, big.mark = ","),
            formatC(r$last, format = "f", digits = 1, big.mark = ","))
  } else {
    sprintf("converged at %s", formatC(r$late_mean, format = "f",
                                       digits = if (abs(r$late_mean) < 10) 2 else 1,
                                       big.mark = ","))
  }
}

#' Build a table whose columns are the arms of one sweep
#'
#' @param d A long-format summary with `response`, `mean`, `ci_lower` and `ci_upper`.
#' @param header Column headings, first the row label heading.
#' @param arms List of named lists, each the column values selecting one arm.
#' @param rows List of row specifications, each `list(label, response, dp, scale)`.
#' @return The table lines.
res_sweep_table <- function(d, header, arms, rows) {
  body <- lapply(rows, function(r) {
    cells <- vapply(arms, function(a) {
      x <- do.call(res_row, c(list(d, r[[2]]), a))
      res_ci(x$mean, x$ci_lower, x$ci_upper, dp = r[[3]], scale = r[[4]], floor0 = TRUE)
    }, character(1))
    c(r[[1]], cells)
  })
  res_table(header, body)
}

# ── Table builders ───────────────────────────────────────────────────────────
# Each builder takes the data directory and returns the lines of one table. The
# formats are those the paper's tables have always printed, which the protocol
# checks parse, so a builder and its check agree by construction.

#' The two scenario profiles the comparative tables compare
SCENARIO_PROFILES <- c("moderate_intensity", "high_intensity")

#' Casualties per campaign by one stage of the casualty flows, at each intensity
#'
#' @param data_dir The data directory.
#' @param stage The flow column to group by: `outcome`, or `route`, the
#'   furthest echelon reached with R2E divided by whether the casualty came
#'   through R2B (flow_route()).
#' @param levels The stage's labels in their row order.
#' @param heading The table's first column heading.
#' @return The table lines: for each label, the mean casualties per campaign and
#'   their share of the campaign's casualties, each with its 95% interval, at
#'   each intensity. A label no replication produced is left out.
#'
#' @details Both columns are Student t intervals of per-replication values,
#'   the count summed over the flows of one replication and the share taken
#'   against that replication's casualties, a replication producing none of a
#'   label counting zero.
flow_stage_table <- function(data_dir, stage, levels, heading) {
  d <- res_read("scenarios/scenario_flow_replications.csv", data_dir)
  d$route <- flow_route(d)
  rows <- lapply(levels, function(lab) {
    cells <- unlist(lapply(SCENARIO_PROFILES, function(sc) {
      x <- d[d$scenario == sc, ]
      reps <- sort(unique(x$replication))
      total <- tapply(x$casualties, factor(x$replication, levels = reps), sum)
      through <- lab == "Passed through R2B"
      hit <- if (through) x[as.logical(x$via_r2b), ] else x[x[[stage]] == lab, ]
      n <- tapply(hit$casualties, factor(hit$replication, levels = reps), sum)
      n[is.na(n)] <- 0
      if (all(n == 0)) return(NULL)
      ci <- res_t_interval(as.numeric(n))
      sh <- res_t_interval(100 * as.numeric(n) / as.numeric(total))
      c(res_ci(ci[["mean"]], ci[["lower"]], ci[["upper"]], dp = 1L, big = TRUE, floor0 = TRUE),
        res_ci(sh[["mean"]], sh[["lower"]], sh[["upper"]], dp = 1L, floor0 = TRUE, unit = "%"))
    }))
    if (length(cells) == 0) return(NULL)
    if (length(cells) == 2) {
      at_moderate <- any(d$scenario == SCENARIO_PROFILES[1] & d[[stage]] %in% lab)
      cells <- if (at_moderate) c(cells, "0.0 [0.0, 0.0]", "0.0% [0.0%, 0.0%]") else
        c("0.0 [0.0, 0.0]", "0.0% [0.0%, 0.0%]", cells)
    }
    c(lab, cells)
  })
  rows <- Filter(Negate(is.null), rows)
  res_table(c(heading, "Moderate intensity: casualties/run", "Moderate intensity: share",
              "High intensity: casualties/run", "High intensity: share"), rows)
}

#' Casualty outcomes table
#'
#' @param data_dir The data directory.
#' @return The table lines, one row per outcome of SCENARIO_FLOW_OUTCOMES.
build_flow_outcomes <- function(data_dir) {
  flow_stage_table(data_dir, "outcome", SCENARIO_FLOW_OUTCOMES, "Outcome")
}

#' Routes of the echelon table, in its row order
#'
#' @details The furthest echelon reached, R2E divided by whether the casualty
#'   came through R2B, and last every casualty who passed through R2B, whether
#'   they stopped there or went on, which the rows above it divide.
FLOW_ROUTES <- c("Not treated", "R1", "R2B", "R2E, via R2B", "R2E, bypassing R2B",
                 "Passed through R2B")

#' The route of each flow, as the echelon table names it
#'
#' @param d Per-replication flows carrying `echelon` and `via_r2b`.
#' @return One route of FLOW_ROUTES per row, short of "Passed through R2B",
#'   which flow_stage_table() reads from `via_r2b` instead.
flow_route <- function(d) {
  via <- as.logical(d$via_r2b)
  ifelse(d$echelon != "R2E", d$echelon,
         ifelse(via, "R2E, via R2B", "R2E, bypassing R2B"))
}

#' Furthest echelon reached table
#'
#' @param data_dir The data directory.
#' @return The table lines, one row per route of FLOW_ROUTES.
build_flow_echelons <- function(data_dir) {
  flow_stage_table(data_dir, "route", FLOW_ROUTES, "Furthest echelon reached")
}

#' Comparative scenario totals table
#'
#' @param data_dir The data directory.
#' @return The table lines.
build_scenario_totals <- function(data_dir) {
  d <- res_read("scenarios/scenario_comparison_totals.csv", data_dir)
  #' Rows of the totals summary for one metric and profile
  #'
  #' @param metric The response key.
  #' @param prof The scenario profile.
  #' @return A one-row data frame.
  pick <- function(metric, prof) d[d$metric == metric & d$scenario == prof, ]
  spec <- list(
    list("Total casualties/run", "total_casualties", 1L, 1, FALSE, 2L),
    list("Wounded in action/run", "wia_count", 1L, 1, FALSE, 2L),
    list("Died of wounds/run", "dow_count", 2L, 1, FALSE, 1L),
    list("Died of wounds, as share of wounded", "dow_rate", 2L, 100, TRUE, 2L),
    list("Time to first incision (hours)", "first_incision_hours", 2L, 1, FALSE, 2L)
  )
  #' One totals cell: the mean with its interval, and the p10 to p90 band for a count
  #'
  #' @param s One row of `spec`.
  #' @param p The scenario profile.
  #' @return The cell text.
  total_cell <- function(s, p) {
    x <- pick(s[[2]], p)
    base <- res_ci(x$mean, x$ci_lower, x$ci_upper, dp = s[[3]], scale = s[[4]], big = TRUE,
                   unit = if (s[[5]]) "%" else "")
    if (s[[5]]) return(base)
    #' Format a p10 to p90 bound, printing zero as `0`
    #'
    #' @param v A value.
    #' @return The formatted bound.
    f <- function(v) if (v == 0) "0" else res_num(v, 1L, big = TRUE)
    sprintf("%s (p10–p90: %s–%s)", base, f(x$p10), f(x$p90))
  }
  rows <- lapply(spec, function(s) {
    cells <- vapply(SCENARIO_PROFILES, function(p) total_cell(s, p), character(1))
    a <- pick(s[[2]], SCENARIO_PROFILES[1])$mean
    b <- pick(s[[2]], SCENARIO_PROFILES[2])$mean
    c(s[[1]], cells, sprintf("%.*f×", s[[6]], b / a))
  })
  res_table(c("Metric", "Moderate intensity", "High intensity", "Ratio"), rows)
}

#' Comparative scenario queue table
#'
#' @param data_dir The data directory.
#' @return The table lines.
build_scenario_queue <- function(data_dir) {
  d <- res_read("scenarios/scenario_queue_groups.csv", data_dir)
  groups <- list(c("R2B operating theatre", "R2B OT"), c("R2B holding beds", "R2B Hold"),
                 c("R2B reception overflow census", "R2B reception overflow"),
                 c("R2E operating theatre", "R2E OT"), c("R2E holding beds", "R2E Hold"),
                 c("R2E post-operative overflow census", "R2E post-operative overflow"),
                 c("R2E staging overflow census", "R2E staging overflow"),
                 c("Ambulance and truck fleets", "Transport"))
  rows <- lapply(groups, function(g) {
    x <- lapply(SCENARIO_PROFILES, function(p) d[d$group == g[2] & d$scenario == p, ])
    cells <- vapply(x, function(r) {
      sprintf("%s [%s, %s]", res_num(r$mean_q, 3L, big = TRUE),
              res_num(r$ci_lower, 3L, big = TRUE), res_num(r$ci_upper, 3L, big = TRUE))
    }, character(1))
    ratio <- if (x[[1]]$mean_q == 0) "not applicable" else
      sprintf("%.2f×", x[[2]]$mean_q / x[[1]]$mean_q)
    c(g[1], cells, ratio)
  })
  res_table(c("Resource group", "Moderate intensity mean queue", "High intensity mean queue",
              "Ratio"), rows)
}

#' Sustained-horizon stability classification table
#'
#' @param data_dir The data directory.
#' @return The table lines.
build_long_horizon_stability <- function(data_dir) {
  d <- res_read("long_horizon/long_horizon_stability.csv", data_dir)
  cell <- res_stability_cell
  spec <- list(
    list("R2E operating theatre queue", "mean_queue", "R2E operating theatres"),
    list("R2E holding bed queue", "mean_queue", "R2E holding beds"),
    list("R2E post-operative overflow census", "mean_queue", "R2E post-operative overflow"),
    list("R2E staging overflow census", "mean_queue", "R2E staging overflow"),
    list("Strategic evacuation backlog", "evac_backlog", "system"),
    list("R2B reception overflow census", "mean_queue", "R2B reception overflow"),
    list("R2B holding bed queue", "mean_queue", "R2B holding beds"),
    list("Casualty arrivals per day", "arrivals", "system"),
    list("Deaths of wounds per day", "dow", "system")
  )
  rows <- lapply(spec, function(s) {
    c(s[[1]], vapply(SCENARIO_PROFILES, function(p) {
      cell(d[d$scenario == p & d$series == s[[2]] & d$subject == s[[3]], ])
    }, character(1)))
  })
  res_table(c("Response", "Moderate intensity", "High intensity"), rows)
}

#' Length of a stability block and of the closing window, in days
#'
#' @details The block length is the sustained-operations protocol's, so the slope
#'   a stability classification reports per block converts to a rate per day
#'   by dividing by it; the closing window is the one every pool figure of this
#'   paper is measured over.
LOAD_BLOCK_DAYS <- 30L

#' Days of the closing window utilisation is measured over
LOAD_CLOSING_DAYS <- 90L

#' Mean and Student t interval of a sample
#'
#' @param x A numeric vector of per-replication values.
#' @return A named vector of `mean`, `lower` and `upper`; the interval is the
#'   95% Student t one about the mean, and degenerate to the mean for a sample
#'   with no spread.
res_t_interval <- function(x) {
  n <- length(x)
  m <- mean(x)
  half <- if (n > 1L && sd(x) > 0) qt(0.975, n - 1L) * sd(x) / sqrt(n) else 0
  c(mean = m, lower = m - half, upper = m + half)
}

#' A late-campaign slope as a shortfall per day
#'
#' @param slope Slope of the block means over the late half of the campaign, in
#'   casualties per block.
#' @param lower,upper Bounds of the interval on that slope.
#' @param block_days Block length in days.
#' @return A named vector of `mean`, `lower` and `upper` in casualties per day.
#'
#' @details A queue whose block means rise by `slope` casualties from one block
#'   to the next is growing by `slope / block_days` casualties a day, which is
#'   the throughput the pool is short by while it grows. The interval is the
#'   slope's own, scaled by the same divisor.
res_shortfall_per_day <- function(slope, lower, upper, block_days = LOAD_BLOCK_DAYS) {
  c(mean = slope / block_days, lower = lower / block_days, upper = upper / block_days)
}

#' Per-replication mean of a daily series over the closing window
#'
#' @param series The long-horizon daily series restricted to one response.
#' @param closing_days Days in the closing window.
#' @return One mean per replication over the last `closing_days` days of the
#'   campaign.
res_closing_means <- function(series, closing_days = LOAD_CLOSING_DAYS) {
  last <- max(series$day)
  inside <- series[series$day > last - closing_days, ]
  as.numeric(tapply(inside$value, inside$replication, mean))
}

#' Shortfall per day and utilisation of each R2E pool and the evacuation backlog
#'
#' @param data_dir The data directory.
#' @return The table lines.
#'
#' @details The shortfall per day is the late-half slope of the 30-day block means
#'   that the stability classification fits, divided by the block length, with the
#'   slope's own 95% interval. Utilisation is the occupancy averaged over the
#'   closing 90 days within each replication, summarised by a Student t interval
#'   across replications. The strategic evacuation backlog and the overflow
#'   censuses count casualties without a bed and have no establishment, so they
#'   carry no utilisation; the intensive care beds carry a utilisation and no
#'   shortfall, a casualty finding none free being placed in overflow rather
#'   than queued.
build_load_shortfall <- function(data_dir) {
  st <- res_read("long_horizon/long_horizon_stability.csv", data_dir)
  series <- res_read("long_horizon/long_horizon_series.csv.gz", data_dir)
  spec <- list(
    list("R2E operating theatres", "mean_queue", "R2E operating theatres", TRUE),
    list("R2E holding beds", "mean_queue", "R2E holding beds", TRUE),
    list("R2E intensive care", NA, "R2E intensive care", TRUE),
    list("R2E post-operative overflow", "mean_queue", "R2E post-operative overflow", FALSE),
    list("R2E staging overflow", "mean_queue", "R2E staging overflow", FALSE),
    list("Strategic evacuation backlog", "evac_backlog", "system", FALSE)
  )
  rows <- lapply(spec, function(s) {
    cells <- unlist(lapply(SCENARIO_PROFILES, function(p) {
      short <- if (is.na(s[[2]])) "no queue forms" else {
        r <- st[st$scenario == p & st$series == s[[2]] & st$subject == s[[3]], ]
        if (nrow(r) != 1L) {
          stop(sprintf("expected one stability row for %s %s under %s, found %d", s[[2]], s[[3]],
                       p, nrow(r)), call. = FALSE)
        }
        f <- res_shortfall_per_day(r$slope, r$ci_lower, r$ci_upper)
        f[abs(f) < 0.0005] <- 0
        res_ci(f[["mean"]], f[["lower"]], f[["upper"]], dp = 3L)
      }
      use <- if (s[[4]]) {
        o <- series[series$scenario == p & series$series == "occupancy" &
                      series$subject == s[[3]], ]
        if (nrow(o) == 0L) stop(sprintf("no occupancy series for %s under %s", s[[3]], p),
                                call. = FALSE)
        u <- res_t_interval(res_closing_means(o))
        res_ci(u[["mean"]], u[["lower"]], min(u[["upper"]], 1), dp = 1L, scale = 100, unit = "%")
      } else "not applicable"
      c(short, use)
    }))
    c(s[[1]], cells)
  })
  res_table(c("Pool", "Moderate: shortfall per day", "Moderate: utilisation",
              "High: shortfall per day", "High: utilisation"), rows)
}

#' Demand ratios between the two casualty intensities
#'
#' @param data_dir The data directory.
#' @return The table lines: the wounded in action, the first surgeries at R2B and
#'   R2E, and the post-definitive recovery dispositions per campaign at each
#'   intensity, with their ratio.
#'
#' @details The surgeries and dispositions are per-replication counts from the
#'   shipped configuration's arm of the tracked hold window and evacuation policy
#'   evidence, summarised by a Student t interval; the wounded in action are the
#'   comparative scenario analysis's.
build_load_demand <- function(data_dir) {
  tot <- res_read("scenarios/scenario_comparison_totals.csv", data_dir)
  hw <- lapply(c("", "_high_intensity"), function(sfx) {
    r <- res_read(res_file("hold_window/hold_window_replications", sfx), data_dir)
    r <- r[r$window_min == 60, ]
    r$r2b_surgeries + r$r2e_first_surgeries
  })
  pol <- list(res_read("policy/policy_sweep_replications.csv", data_dir),
              res_read("policy/establishment_sweep_high_intensity_replications.csv", data_dir))
  disp <- lapply(pol, function(r) {
    r <- r[r$policy_days == 21 & (is.na(r$hold_beds) | r$hold_beds == 30), ]
    r$dispositions
  })
  wia <- lapply(SCENARIO_PROFILES, function(p) {
    x <- tot[tot$metric == "wia_count" & tot$scenario == p, ]
    c(mean = x$mean, lower = x$ci_lower, upper = x$ci_upper)
  })
  #' One row of the demand table
  #'
  #' @param label Row label.
  #' @param ints List of two interval vectors, moderate then high.
  #' @return The row's four cells.
  one <- function(label, ints) {
    c(label, vapply(ints, function(i) {
      res_ci(i[["mean"]], i[["lower"]], i[["upper"]], dp = 1L, big = TRUE)
    }, character(1)), sprintf("%.2f×", ints[[2]][["mean"]] / ints[[1]][["mean"]]))
  }
  res_table(c("Demand measure", "Moderate intensity", "High intensity", "Ratio"),
            list(one("Wounded in action/run", wia),
                 one("R2B and R2E first surgeries/run", lapply(hw, res_t_interval)),
                 one("Post-definitive recovery dispositions/run",
                     lapply(disp, res_t_interval))))
}

#' Arm that the surgical team sweep's differences are measured against
SURGICAL_TEAM_BASELINE <- "R2E 3, R2B 1"

#' Responses of the surgical team sweep, as `list(label, response, dp, scale)`
#'
#' @details The same set, in the same order, in the summary table and the paired
#'   table, so a reader finds a response in the same row of both. The scale of
#'   100 turns a share into percentage points.
SURGICAL_TEAM_ROWS <- list(
  list("R2E theatre mean queue", "theatre_mean_queue", 2L, 1),
  list("Diverted, team off shift", "diverted_offshift", 1L, 1),
  list("Diverted, theatre busy", "diverted_busy", 1L, 1),
  list("R2B surgeries", "r2b_surgeries", 1L, 1),
  list("R2E first surgeries", "r2e_first_surgeries", 1L, 1),
  list("R2E theatre entry deferred", "r2e_theatre_deferred", 1L, 1),
  list("Released with repair outstanding", "released_unrepaired", 1L, 1),
  list("Died of wounds", "total_dow", 2L, 1),
  list("Returns to duty", "total_rtd", 1L, 1),
  list("Post-definitive ICU access (%)", "post_definitive_icu_share", 1L, 100)
)

#' Surgical team sweep table: each response and the queue's classification, by arm
#'
#' @param data_dir The data directory.
#' @param suffix Scenario suffix of the evidence files, `""` for the shipped
#'   configuration or `"_high_intensity"` for the high-intensity set.
#' @return The table lines, one column per arm.
#'
#' @details The classification and the shortfall per day are those of the R2E
#'   theatre queue's late-half fit, read from the stability file the sweep wrote
#'   from its own daily series, and are printed in the stability table's form
#'   so the two sections state the same verdict in the same words.
build_surgical_team <- function(data_dir, suffix = "") {
  d <- res_read(res_file("surgical_teams/surgical_team_sweep_summary", suffix), data_dir)
  st <- res_read(res_file("surgical_teams/surgical_team_sweep_stability", suffix), data_dir)
  arms <- unique(d$arm)
  #' One response's row across the arms
  #'
  #' @param label Row label.
  #' @param response Response key.
  #' @param dp Decimal places.
  #' @param scale Multiplier, 100 for a share.
  #' @return The row's cells.
  one <- function(label, response, dp, scale) {
    c(label, vapply(arms, function(a) {
      x <- d[d$arm == a & d$response == response, ]
      if (nrow(x) != 1L) stop(sprintf("expected one '%s' row for arm '%s', found %d", response,
                                      a, nrow(x)), call. = FALSE)
      res_ci(x$mean, x$ci_lower, x$ci_upper, dp = dp, scale = scale, floor0 = TRUE)
    }, character(1)))
  }
  #' The queue's classification for one arm, in the stability table's words
  #'
  #' @param a Arm label.
  #' @return The cell text.
  verdict <- function(a) {
    r <- st[st$arm == a, ]
    if (nrow(r) != 1L) stop(sprintf("expected one stability row for arm '%s', found %d", a,
                                    nrow(r)), call. = FALSE)
    res_stability_cell(r)
  }
  #' The queue's shortfall per day for one arm, with its interval
  #'
  #' @param a Arm label.
  #' @return The cell text.
  shortfall <- function(a) {
    r <- st[st$arm == a, ]
    f <- c(r$shortfall_per_day, r$shortfall_lower, r$shortfall_upper)
    f[abs(f) < 0.0005] <- 0
    res_ci(f[1], f[2], f[3], dp = 3L)
  }
  rows <- c(
    list(one(SURGICAL_TEAM_ROWS[[1]][[1]], SURGICAL_TEAM_ROWS[[1]][[2]],
             SURGICAL_TEAM_ROWS[[1]][[3]], SURGICAL_TEAM_ROWS[[1]][[4]]),
         c("R2E theatre queue, late-half classification", vapply(arms, verdict, character(1))),
         c("R2E theatre queue shortfall per day", vapply(arms, shortfall, character(1)))),
    lapply(SURGICAL_TEAM_ROWS[-1], function(r) one(r[[1]], r[[2]], r[[3]], r[[4]]))
  )
  header <- c("Response", ifelse(arms == SURGICAL_TEAM_BASELINE, paste(arms, "(shipped)"), arms))
  res_table(header, rows)
}

#' Surgical team sweep table of paired differences against the shipped establishment
#'
#' @param data_dir The data directory.
#' @param suffix Scenario suffix of the evidence files.
#' @return The table lines, one column per arm other than the shipped one.
build_surgical_team_paired <- function(data_dir, suffix = "") {
  d <- res_read(res_file("surgical_teams/surgical_team_sweep_paired", suffix), data_dir)
  arms <- unique(d$to)
  rows <- lapply(SURGICAL_TEAM_ROWS, function(r) {
    c(r[[1]], vapply(arms, function(a) {
      x <- d[d$to == a & d$response == r[[2]], ]
      if (nrow(x) != 1L) stop(sprintf("expected one '%s' paired row for arm '%s', found %d",
                                      r[[2]], a, nrow(x)), call. = FALSE)
      paste0(sprintf("%s [%s, %s]", res_num(x$difference * r[[4]], r[[3]], plus = TRUE),
                     res_num(x$ci_lower * r[[4]], r[[3]], plus = TRUE),
                     res_num(x$ci_upper * r[[4]], r[[3]], plus = TRUE)), res_holm_mark(x))
    }, character(1)))
  })
  res_table(c("Paired difference against the shipped establishment", arms), rows)
}

#' Arm the intensive care bed sweep's differences are measured against
ICU_BED_BASELINE <- "4 beds"

#' R2E intensive care nurses fielded in total at the shipped three sections
#'
#' @details Three sections of four nurses and an intensivist each, from
#'   `env_data.json`; the ratio of nurses to beds the sweep reports is this
#'   figure over the bed count. It is a staffing cost the model does not charge,
#'   no intensive care stay seizing the section.
ICU_BED_NURSES_TOTAL <- 12

#' Responses of the intensive care bed sweep, as `list(label, response, dp, scale)`
#'
#' @details The same set, in the same order, in the summary table and the paired
#'   table, so a reader finds a response in the same row of both. The scale of
#'   100 turns a share into percentage points.
ICU_BED_ROWS <- list(
  list("R2E post-operative overflow census", "overflow_r2e_post_op", 2L, 1),
  list("R2E ICU occupancy (%)", "icu_occupancy", 1L, 100),
  list("R2E holding mean queue", "hold_mean_queue", 2L, 1),
  list("Post-operative care in a holding bed (%)", "postop_degraded_share", 1L, 100),
  list("Post-definitive ICU access (%)", "post_definitive_icu_share", 1L, 100),
  list("R2E theatre entry deferred", "r2e_theatre_deferred", 1L, 1),
  list("Died of wounds", "total_dow", 2L, 1),
  list("Returns to duty", "total_rtd", 1L, 1),
  list("Critical-route evacuation wait (days)", "mean_evac_wait_critical", 2L, 1),
  list("Role 4 peak census", "role4_peak", 1L, 1),
  list("Role 4 closing mean census", "role4_sustained", 1L, 1)
)

#' Intensive care bed sweep table: each response and the queues' classification, by arm
#'
#' @param data_dir The data directory.
#' @param suffix Scenario suffix of the evidence files, `""` for the shipped
#'   configuration or `"_high_intensity"` for the high-intensity set.
#' @return The table lines, one column per arm.
#'
#' @details The classifications and shortfalls per day are those of the R2E
#'   intensive care and holding queues' late-half fits, read from the stability
#'   file the sweep wrote from its own daily series, in the stability table's
#'   words. The nurses per bed row is the shipped total over the bed count.
build_icu_bed <- function(data_dir, suffix = "") {
  d <- res_read(res_file("icu_beds/icu_bed_sweep_summary", suffix), data_dir)
  st <- res_read(res_file("icu_beds/icu_bed_sweep_stability", suffix), data_dir)
  arms <- unique(d$arm)
  #' One response's row across the arms
  #'
  #' @param label Row label.
  #' @param response Response key.
  #' @param dp Decimal places.
  #' @param scale Multiplier, 100 for a share.
  #' @return The row's cells.
  one <- function(label, response, dp, scale) {
    c(label, vapply(arms, function(a) {
      x <- d[d$arm == a & d$response == response, ]
      if (nrow(x) != 1L) stop(sprintf("expected one '%s' row for arm '%s', found %d", response,
                                      a, nrow(x)), call. = FALSE)
      res_ci(x$mean, x$ci_lower, x$ci_upper, dp = dp, scale = scale, floor0 = TRUE)
    }, character(1)))
  }
  #' One pool's stability row for one arm
  #'
  #' @param a Arm label.
  #' @param pool Pool name.
  #' @return The one stability row.
  stab <- function(a, pool) {
    r <- st[st$arm == a & st$pool == pool, ]
    if (nrow(r) != 1L) stop(sprintf("expected one stability row for arm '%s', pool '%s', found %d",
                                    a, pool, nrow(r)), call. = FALSE)
    r
  }
  #' A pool's classification for one arm, in the stability table's words
  #'
  #' @param pool Pool name.
  #' @return A function of the arm label returning the cell text.
  verdict <- function(pool) function(a) res_stability_cell(stab(a, pool))
  #' A pool's shortfall per day for one arm, with its interval
  #'
  #' @param pool Pool name.
  #' @return A function of the arm label returning the cell text.
  shortfall <- function(pool) function(a) {
    r <- stab(a, pool)
    f <- c(r$shortfall_per_day, r$shortfall_lower, r$shortfall_upper)
    f[abs(f) < 0.0005] <- 0
    res_ci(f[1], f[2], f[3], dp = 3L)
  }
  beds <- as.numeric(sub(" beds$", "", arms))
  rows <- c(
    list(c("Nurses per ICU bed at three sections", sprintf("%.2f", ICU_BED_NURSES_TOTAL / beds)),
         one(ICU_BED_ROWS[[1]][[1]], ICU_BED_ROWS[[1]][[2]], ICU_BED_ROWS[[1]][[3]],
             ICU_BED_ROWS[[1]][[4]]),
         c("R2E post-operative overflow, late-half classification",
           vapply(arms, verdict("R2E post-operative overflow"), character(1))),
         c("R2E post-operative overflow growth per day",
           vapply(arms, shortfall("R2E post-operative overflow"), character(1)))),
    lapply(ICU_BED_ROWS[2:3], function(r) one(r[[1]], r[[2]], r[[3]], r[[4]])),
    list(c("R2E holding queue, late-half classification",
           vapply(arms, verdict("R2E holding beds"), character(1))),
         c("R2E holding queue shortfall per day",
           vapply(arms, shortfall("R2E holding beds"), character(1))),
         c("R2E staging overflow, late-half classification",
           vapply(arms, verdict("R2E staging overflow"), character(1)))),
    lapply(ICU_BED_ROWS[-(1:3)], function(r) one(r[[1]], r[[2]], r[[3]], r[[4]]))
  )
  header <- c("Response", ifelse(arms == ICU_BED_BASELINE, paste(arms, "(shipped)"), arms))
  res_table(header, rows)
}

#' Intensive care bed sweep table of paired differences against the shipped establishment
#'
#' @param data_dir The data directory.
#' @param suffix Scenario suffix of the evidence files.
#' @return The table lines, one column per arm other than the shipped one.
build_icu_bed_paired <- function(data_dir, suffix = "") {
  d <- res_read(res_file("icu_beds/icu_bed_sweep_paired", suffix), data_dir)
  arms <- unique(d$to)
  rows <- lapply(ICU_BED_ROWS, function(r) {
    c(r[[1]], vapply(arms, function(a) {
      x <- d[d$to == a & d$response == r[[2]], ]
      if (nrow(x) != 1L) stop(sprintf("expected one '%s' paired row for arm '%s', found %d",
                                      r[[2]], a, nrow(x)), call. = FALSE)
      paste0(sprintf("%s [%s, %s]", res_num(x$difference * r[[4]], r[[3]], plus = TRUE),
                     res_num(x$ci_lower * r[[4]], r[[3]], plus = TRUE),
                     res_num(x$ci_upper * r[[4]], r[[3]], plus = TRUE)), res_holm_mark(x))
    }, character(1)))
  })
  res_table(c("Paired difference against the shipped establishment", arms), rows)
}

#' Arm the theatre establishment sweep's differences are measured against
OT_BED_BASELINE <- "2 theatres, 3 sections"

#' Responses of the theatre establishment sweep, as `list(label, response, dp, scale)`
#'
#' @details The same set, in the same order, in the summary table and the paired
#'   table, so a reader finds a response in the same row of both. The scale of
#'   100 turns a share into percentage points.
OT_BED_ROWS <- list(
  list("R2E theatre mean queue", "theatre_mean_queue", 2L, 1),
  list("R2E theatre occupancy (%)", "theatre_occupancy", 1L, 100),
  list("R2E first surgeries", "r2e_first_surgeries", 1L, 1),
  list("R2E theatre entry deferred", "r2e_theatre_deferred", 1L, 1),
  list("Released with definitive repair outstanding", "released_unrepaired", 1L, 1),
  list("Diverted from R2B, theatre busy", "diverted_busy", 1L, 1),
  list("R2E ICU occupancy (%)", "icu_occupancy", 1L, 100),
  list("R2E post-operative overflow census", "overflow_r2e_post_op", 2L, 1),
  list("R2E holding mean queue", "hold_mean_queue", 2L, 1),
  list("Post-definitive ICU access (%)", "post_definitive_icu_share", 1L, 100),
  list("Died of wounds", "total_dow", 2L, 1),
  list("Returns to duty", "total_rtd", 1L, 1)
)

#' Theatre and section counts of a theatre sweep arm label
#'
#' @param arm Arm label, such as "3 theatres, 6 sections".
#' @return Integer vector of the theatre and section counts.
ot_bed_counts <- function(arm) {
  as.integer(regmatches(arm, gregexpr("[0-9]+", arm))[[1]])
}

#' Theatre establishment sweep table: each response and the pools' classification, by arm
#'
#' @param data_dir The data directory.
#' @param suffix Scenario suffix of the evidence files, `""` for the shipped
#'   configuration or `"_high_intensity"` for the high-intensity set.
#' @return The table lines, one column per arm.
#'
#' @details The first row states the sections on the larger shift against the
#'   theatres, the ratio the arms were chosen on: odd sections take the first
#'   shift, so the larger shift carries half the sections rounded up. The
#'   classifications and shortfalls per day are those of the late-half fits,
#'   read from the stability file the sweep wrote from its own daily series.
build_ot_bed <- function(data_dir, suffix = "") {
  d <- res_read(res_file("ot_beds/ot_bed_sweep_summary", suffix), data_dir)
  st <- res_read(res_file("ot_beds/ot_bed_sweep_stability", suffix), data_dir)
  arms <- unique(d$arm)
  #' One response's row across the arms
  #'
  #' @param r One entry of OT_BED_ROWS.
  #' @return The row's cells.
  one <- function(r) {
    c(r[[1]], vapply(arms, function(a) {
      x <- d[d$arm == a & d$response == r[[2]], ]
      if (nrow(x) != 1L) stop(sprintf("expected one '%s' row for arm '%s', found %d", r[[2]],
                                      a, nrow(x)), call. = FALSE)
      res_ci(x$mean, x$ci_lower, x$ci_upper, dp = r[[3]], scale = r[[4]], floor0 = TRUE)
    }, character(1)))
  }
  #' One pool's stability row for one arm
  #'
  #' @param a Arm label.
  #' @param pool Pool name.
  #' @return The one stability row.
  stab <- function(a, pool) {
    r <- st[st$arm == a & st$pool == pool, ]
    if (nrow(r) != 1L) stop(sprintf("expected one stability row for arm '%s', pool '%s', found %d",
                                    a, pool, nrow(r)), call. = FALSE)
    r
  }
  #' A pool's classification row across the arms, in the stability table's words
  #'
  #' @param label Row label.
  #' @param pool Pool name.
  #' @return The row's cells.
  verdict <- function(label, pool) {
    c(label, vapply(arms, function(a) res_stability_cell(stab(a, pool)), character(1)))
  }
  #' A pool's shortfall per day across the arms, with its interval
  #'
  #' @param label Row label.
  #' @param pool Pool name.
  #' @return The row's cells.
  shortfall <- function(label, pool) {
    c(label, vapply(arms, function(a) {
      r <- stab(a, pool)
      f <- c(r$shortfall_per_day, r$shortfall_lower, r$shortfall_upper)
      f[abs(f) < 0.0005] <- 0
      res_ci(f[1], f[2], f[3], dp = 3L)
    }, character(1)))
  }
  on_shift <- vapply(arms, function(a) {
    n <- ot_bed_counts(a)
    sprintf("%d against %d", as.integer(ceiling(n[2] / 2)), n[1])
  }, character(1))
  by_key <- stats::setNames(OT_BED_ROWS, vapply(OT_BED_ROWS, `[[`, "", 2L))
  rows <- list(
    c("Sections on the larger shift against theatres", on_shift),
    one(by_key$theatre_mean_queue),
    verdict("R2E theatre queue, late-half classification", "R2E operating theatres"),
    shortfall("R2E theatre queue shortfall per day", "R2E operating theatres"),
    one(by_key$theatre_occupancy), one(by_key$r2e_first_surgeries),
    one(by_key$r2e_theatre_deferred), one(by_key$released_unrepaired),
    one(by_key$diverted_busy), one(by_key$icu_occupancy),
    one(by_key$overflow_r2e_post_op),
    verdict("R2E post-operative overflow, late-half classification",
            "R2E post-operative overflow"),
    one(by_key$hold_mean_queue),
    verdict("R2E holding queue, late-half classification", "R2E holding beds"),
    verdict("R2E staging overflow, late-half classification", "R2E staging overflow"),
    one(by_key$post_definitive_icu_share), one(by_key$total_dow), one(by_key$total_rtd)
  )
  header <- c("Response", ifelse(arms == OT_BED_BASELINE, paste(arms, "(shipped)"), arms))
  res_table(header, rows)
}

#' Theatre establishment sweep table of paired differences
#'
#' @param data_dir The data directory.
#' @param suffix Scenario suffix of the evidence files.
#' @return The table lines, one column per comparison.
#'
#' @details A comparison against the shipped establishment is headed by its arm
#'   alone; the one comparison taken against another arm, the third theatre at
#'   six sections, is headed by both arms.
build_ot_bed_paired <- function(data_dir, suffix = "") {
  d <- res_read(res_file("ot_beds/ot_bed_sweep_paired", suffix), data_dir)
  pairs <- unique(d[, c("from", "to")])
  heads <- ifelse(pairs$from == OT_BED_BASELINE, pairs$to,
                  paste(pairs$to, "against", pairs$from))
  rows <- lapply(OT_BED_ROWS, function(r) {
    c(r[[1]], vapply(seq_len(nrow(pairs)), function(k) {
      x <- d[d$from == pairs$from[k] & d$to == pairs$to[k] & d$response == r[[2]], ]
      if (nrow(x) != 1L) stop(sprintf("expected one '%s' paired row for '%s', found %d",
                                      r[[2]], heads[k], nrow(x)), call. = FALSE)
      paste0(sprintf("%s [%s, %s]", res_num(x$difference * r[[4]], r[[3]], plus = TRUE),
                     res_num(x$ci_lower * r[[4]], r[[3]], plus = TRUE),
                     res_num(x$ci_upper * r[[4]], r[[3]], plus = TRUE)), res_holm_mark(x))
    }, character(1)))
  })
  res_table(c("Paired difference", heads), rows)
}

#' Evidence file stem of the surgery and post-operative bed sweep, with its scenario suffix
POST_OP_STEM <- "post_op_capacity/post_op_capacity_%s_high_intensity.csv"

#' Arm of the shipped establishment in the surgery and post-operative bed sweep
POST_OP_BASELINE <- "3 sections, 2 theatres, 4 ICU, 30 hold"

#' Arm of the added surgery alone, at the shipped beds
POST_OP_SURGERY <- "6 sections, 3 theatres, 4 ICU, 30 hold"

#' Columns of the post-operative care table, as `list(label, response, dp, scale)`,
#' or `list(label, pool)` for a pool's classification
POST_OP_CARE_COLUMNS <- list(
  list("R2E ICU occupancy (%)", "icu_occupancy", 1L, 100),
  list("Post-definitive ICU access (%)", "post_definitive_icu_share", 1L, 100),
  list("R2E post-operative overflow census", "overflow_r2e_post_op", 2L, 1),
  list("Post-operative overflow, late-half classification", "R2E post-operative overflow"),
  list("R2E holding occupancy (%)", "hold_occupancy", 1L, 100),
  list("R2E holding mean queue", "hold_mean_queue", 2L, 1),
  list("Holding queue, late-half classification", "R2E holding beds")
)

#' Columns of the outcome table, in the post-operative care table's form
POST_OP_OUTCOME_COLUMNS <- list(
  list("R2E theatre mean queue", "theatre_mean_queue", 2L, 1),
  list("Released with definitive repair outstanding", "released_unrepaired", 1L, 1),
  list("Staging overflow, late-half classification", "R2E staging overflow"),
  list("Died of wounds", "total_dow", 2L, 1),
  list("Returns to duty", "total_rtd", 1L, 1)
)

#' Columns of the paired tables, as `list(label, response, dp, scale)`
POST_OP_PAIRED_COLUMNS <- list(
  list("R2E ICU occupancy (%)", "icu_occupancy", 1L, 100),
  list("Post-definitive ICU access (%)", "post_definitive_icu_share", 1L, 100),
  list("R2E post-operative overflow census", "overflow_r2e_post_op", 2L, 1),
  list("R2E holding mean queue", "hold_mean_queue", 2L, 1),
  list("Died of wounds", "total_dow", 2L, 1),
  list("Returns to duty", "total_rtd", 1L, 1)
)

#' Surgery and post-operative bed sweep table: one row per arm, one column per measure
#'
#' @param data_dir The data directory.
#' @param columns POST_OP_CARE_COLUMNS or POST_OP_OUTCOME_COLUMNS.
#' @return The table lines.
#'
#' @details A column of four entries is a response's mean and 95% interval; a
#'   column of two is a pool's late-half classification, read from the stability
#'   file the sweep wrote from its own daily series. Arms are read in the order
#'   the summary lists them, the shipped establishment first.
build_post_op <- function(data_dir, columns) {
  d <- res_read(sprintf(POST_OP_STEM, "summary"), data_dir)
  st <- res_read(sprintf(POST_OP_STEM, "stability"), data_dir)
  arms <- unique(d$arm)
  rows <- lapply(arms, function(a) {
    cells <- vapply(columns, function(cl) {
      if (length(cl) == 2L) {
        r <- st[st$arm == a & st$pool == cl[[2]], ]
        if (nrow(r) != 1L) stop(sprintf("expected one stability row for '%s', pool '%s'", a,
                                        cl[[2]]), call. = FALSE)
        return(res_stability_cell(r))
      }
      x <- d[d$arm == a & d$response == cl[[2]], ]
      if (nrow(x) != 1L) stop(sprintf("expected one '%s' row for arm '%s', found %d", cl[[2]],
                                      a, nrow(x)), call. = FALSE)
      res_ci(x$mean, x$ci_lower, x$ci_upper, dp = cl[[3]], scale = cl[[4]], floor0 = TRUE)
    }, character(1))
    c(if (a == POST_OP_BASELINE) paste(a, "(shipped)") else a, cells)
  })
  res_table(c("Establishment", vapply(columns, `[[`, "", 1L)), rows)
}

#' Surgery and post-operative bed sweep paired differences against one arm
#'
#' @param data_dir The data directory.
#' @param from The arm the differences are taken against: POST_OP_BASELINE or
#'   POST_OP_SURGERY.
#' @return The table lines, one row per arm compared.
#'
#' @details Each cell is the paired difference with its 95% interval, a dagger
#'   marking one whose interval excludes zero but which fails Holm's adjustment
#'   over every row of the experiment's paired file.
build_post_op_paired <- function(data_dir, from) {
  d <- res_read(sprintf(POST_OP_STEM, "paired"), data_dir)
  d <- d[d$from == from, ]
  arms <- unique(d$to)
  rows <- lapply(arms, function(a) {
    c(a, vapply(POST_OP_PAIRED_COLUMNS, function(cl) {
      x <- d[d$to == a & d$response == cl[[2]], ]
      if (nrow(x) != 1L) stop(sprintf("expected one '%s' paired row for '%s', found %d",
                                      cl[[2]], a, nrow(x)), call. = FALSE)
      paste0(sprintf("%s [%s, %s]", res_num(x$difference * cl[[4]], cl[[3]], plus = TRUE),
                     res_num(x$ci_lower * cl[[4]], cl[[3]], plus = TRUE),
                     res_num(x$ci_upper * cl[[4]], cl[[3]], plus = TRUE)), res_holm_mark(x))
    }, character(1)))
  })
  res_table(c(sprintf("Paired difference against %s", from),
              vapply(POST_OP_PAIRED_COLUMNS, `[[`, "", 1L)), rows)
}

#' Arm of the shipped establishment in the R2B second theatre sweep
R2B_THEATRE_BASELINE <- "R2B 1 section, 1 theatre"

#' Responses of the R2B second theatre sweep, as `list(label, response, dp, scale)`
#'
#' @details The forward responses first, then the R2E load behind them and the
#'   outcomes. A response the paired file does not carry, the off-shift
#'   diversions and the pre-open hold being zero by construction at two or more
#'   sections, is printed in the summary table alone.
R2B_THEATRE_ROWS <- list(
  list("R2B surgeries", "r2b_surgeries", 1L, 1),
  list("Diverted from R2B, team off shift", "diverted_offshift", 1L, 1),
  list("Diverted from R2B, theatre busy", "diverted_busy", 1L, 1),
  list("Held at R2B for a team about to come on shift", "held_r2b", 1L, 1),
  list("R2B theatre occupancy (%)", "r2b_theatre_occupancy", 1L, 100),
  list("R2E theatre mean queue", "theatre_mean_queue", 2L, 1),
  list("R2E first surgeries", "r2e_first_surgeries", 1L, 1),
  list("Released with definitive repair outstanding", "released_unrepaired", 1L, 1),
  list("R2E post-operative overflow census", "overflow_r2e_post_op", 2L, 1),
  list("Died of wounds", "total_dow", 2L, 1),
  list("Returns to duty", "total_rtd", 1L, 1)
)

#' R2B second theatre sweep table: each response by arm
#'
#' @param data_dir The data directory.
#' @param suffix Scenario suffix of the evidence files, `""` for the shipped
#'   configuration or `"_high_intensity"` for the high-intensity set.
#' @return The table lines, one column per arm.
#'
#' @details The first row states the sections on the larger shift against the
#'   theatres per unit, the ratio that decides whether a second theatre can
#'   host a second operation. The R2E theatre queue's classification is read
#'   from the stability file the sweep wrote from its own daily series.
build_r2b_theatre <- function(data_dir, suffix = "") {
  d <- res_read(res_file("r2b_theatre/r2b_theatre_sweep_summary", suffix), data_dir)
  st <- res_read(res_file("r2b_theatre/r2b_theatre_sweep_stability", suffix), data_dir)
  arms <- unique(d$arm)
  #' One response's row across the arms
  #'
  #' @param r One entry of R2B_THEATRE_ROWS.
  #' @return The row's cells.
  one <- function(r) {
    c(r[[1]], vapply(arms, function(a) {
      x <- d[d$arm == a & d$response == r[[2]], ]
      if (nrow(x) != 1L) stop(sprintf("expected one '%s' row for arm '%s', found %d", r[[2]],
                                      a, nrow(x)), call. = FALSE)
      res_ci(x$mean, x$ci_lower, x$ci_upper, dp = r[[3]], scale = r[[4]], floor0 = TRUE)
    }, character(1)))
  }
  on_shift <- vapply(arms, function(a) {
    n <- ot_bed_counts(sub("^R2B ", "", a))
    sprintf("%d against %d", as.integer(ceiling(n[1] / 2)), n[2])
  }, character(1))
  queue_verdict <- vapply(arms, function(a) {
    r <- st[st$arm == a & st$pool == "R2E operating theatres", ]
    if (nrow(r) != 1L) stop(sprintf("expected one R2E theatre stability row for arm '%s'", a),
                            call. = FALSE)
    res_stability_cell(r)
  }, character(1))
  rows <- c(
    list(c("Sections on the larger shift against theatres, per unit", on_shift)),
    lapply(R2B_THEATRE_ROWS[1:6], one),
    list(c("R2E theatre queue, late-half classification", queue_verdict)),
    lapply(R2B_THEATRE_ROWS[7:11], one)
  )
  header <- c("Response", ifelse(arms == R2B_THEATRE_BASELINE, paste(arms, "(shipped)"), arms))
  res_table(header, rows)
}

#' R2B second theatre sweep table of paired differences
#'
#' @param data_dir The data directory.
#' @param suffix Scenario suffix of the evidence files.
#' @return The table lines, one column per comparison.
#'
#' @details A comparison against the shipped establishment is headed by its arm
#'   alone; a step against the arm before it is headed by both arms. Each cell
#'   carries a dagger where its interval excludes zero but the difference fails
#'   Holm's adjustment over every row of the intensity's paired file.
build_r2b_theatre_paired <- function(data_dir, suffix = "") {
  d <- res_read(res_file("r2b_theatre/r2b_theatre_sweep_paired", suffix), data_dir)
  pairs <- unique(d[, c("from", "to")])
  heads <- ifelse(pairs$from == R2B_THEATRE_BASELINE, pairs$to,
                  paste(pairs$to, "against", pairs$from))
  carried <- Filter(function(r) r[[2]] %in% d$response, R2B_THEATRE_ROWS)
  rows <- lapply(carried, function(r) {
    c(r[[1]], vapply(seq_len(nrow(pairs)), function(k) {
      x <- d[d$from == pairs$from[k] & d$to == pairs$to[k] & d$response == r[[2]], ]
      if (nrow(x) != 1L) stop(sprintf("expected one '%s' paired row for '%s', found %d",
                                      r[[2]], heads[k], nrow(x)), call. = FALSE)
      paste0(sprintf("%s [%s, %s]", res_num(x$difference * r[[4]], r[[3]], plus = TRUE),
                     res_num(x$ci_lower * r[[4]], r[[3]], plus = TRUE),
                     res_num(x$ci_upper * r[[4]], r[[3]], plus = TRUE)), res_holm_mark(x))
    }, character(1)))
  })
  res_table(c("Paired difference", heads), rows)
}

#' Arm of the shipped establishment in the surgical package sweep
PACKAGE_BASELINE <- "Shipped"

#' The surgical package sweep's file stem, high intensity being its only scenario
PACKAGE_STEM <- "surgical_package/surgical_package_%s_high_intensity.csv"

#' Responses of the surgical package sweep, as `list(label, response, dp, scale)`
#'
#' @details The forward surgery first, then the R2E surgery, the post-operative
#'   care behind it and the outcomes, the order the package acts in.
PACKAGE_ROWS <- list(
  list("R2B surgeries", "r2b_surgeries", 1L, 1),
  list("Diverted from R2B, theatre busy", "diverted_busy", 1L, 1),
  list("R2E theatre mean queue", "theatre_mean_queue", 2L, 1),
  list("R2E first surgeries", "r2e_first_surgeries", 1L, 1),
  list("Released with definitive repair outstanding", "released_unrepaired", 1L, 1),
  list("R2E intensive care occupancy (%)", "icu_occupancy", 1L, 100),
  list("Post-definitive care in an intensive care bed (%)", "post_definitive_icu_share", 1L,
       100),
  list("R2E post-operative overflow census", "overflow_r2e_post_op", 2L, 1),
  list("R2E holding mean queue", "hold_mean_queue", 2L, 1),
  list("Died of wounds", "total_dow", 2L, 1),
  list("Returns to duty", "total_rtd", 1L, 1)
)

#' Surgical package sweep table: each response by arm
#'
#' @param data_dir The data directory.
#' @return The table lines, one column per arm.
#'
#' @details The first two rows state each arm's establishment, so a column can
#'   be read without the arm's name. The R2E theatre and post-operative overflow
#'   classifications are read from the stability file the sweep wrote from its
#'   own daily series.
build_surgical_package <- function(data_dir) {
  d <- res_read(sprintf(PACKAGE_STEM, "summary"), data_dir)
  st <- res_read(sprintf(PACKAGE_STEM, "stability"), data_dir)
  arms <- unique(d$arm)
  #' One response's row across the arms
  #'
  #' @param r One entry of PACKAGE_ROWS.
  #' @return The row's cells.
  one <- function(r) {
    c(r[[1]], vapply(arms, function(a) {
      x <- d[d$arm == a & d$response == r[[2]], ]
      if (nrow(x) != 1L) stop(sprintf("expected one '%s' row for arm '%s', found %d", r[[2]],
                                      a, nrow(x)), call. = FALSE)
      res_ci(x$mean, x$ci_lower, x$ci_upper, dp = r[[3]], scale = r[[4]], floor0 = TRUE)
    }, character(1)))
  }
  #' One pool's late-half classification across the arms
  #'
  #' @param pool Pool label as the stability file names it.
  #' @return The row's cells.
  verdict <- function(pool) {
    c(sprintf("%s, late-half classification", pool), vapply(arms, function(a) {
      r <- st[st$arm == a & st$pool == pool, ]
      if (nrow(r) != 1L) stop(sprintf("expected one '%s' stability row for arm '%s'", pool, a),
                              call. = FALSE)
      res_stability_cell(r)
    }, character(1)))
  }
  rows <- c(
    lapply(PACKAGE_ROWS[1:3], one),
    list(verdict("R2E operating theatres")),
    lapply(PACKAGE_ROWS[4:8], one),
    list(verdict("R2E post-operative overflow")),
    lapply(PACKAGE_ROWS[9:11], one)
  )
  res_table(c("Response", arms), rows)
}

#' Surgical package sweep table of paired differences
#'
#' @param data_dir The data directory.
#' @param against_shipped TRUE for the comparisons against the shipped
#'   establishment, FALSE for the steps within the package.
#' @return The table lines, one column per comparison.
#'
#' @details A comparison against the shipped establishment is headed by its arm
#'   alone; a step is headed by both arms. Each cell carries a dagger where its
#'   interval excludes zero but the difference fails Holm's adjustment over
#'   every row of the paired file.
build_surgical_package_paired <- function(data_dir, against_shipped = TRUE) {
  d <- res_read(sprintf(PACKAGE_STEM, "paired"), data_dir)
  pairs <- unique(d[, c("from", "to")])
  pairs <- pairs[(pairs$from == PACKAGE_BASELINE) == against_shipped, ]
  heads <- if (against_shipped) pairs$to else paste(pairs$to, "against", pairs$from)
  carried <- Filter(function(r) r[[2]] %in% d$response, PACKAGE_ROWS)
  rows <- lapply(carried, function(r) {
    c(r[[1]], vapply(seq_len(nrow(pairs)), function(k) {
      x <- d[d$from == pairs$from[k] & d$to == pairs$to[k] & d$response == r[[2]], ]
      if (nrow(x) != 1L) stop(sprintf("expected one '%s' paired row for '%s', found %d",
                                      r[[2]], heads[k], nrow(x)), call. = FALSE)
      paste0(sprintf("%s [%s, %s]", res_num(x$difference * r[[4]], r[[3]], plus = TRUE),
                     res_num(x$ci_lower * r[[4]], r[[3]], plus = TRUE),
                     res_num(x$ci_upper * r[[4]], r[[3]], plus = TRUE)), res_holm_mark(x))
    }, character(1)))
  })
  res_table(c("Paired difference", heads), rows)
}

#' Arm the critical-care places sweep's differences are measured against
AIRLIFT_PLACES_BASELINE <- "36/54, 7 days"

#' Responses of the critical-care places sweep, as `list(label, response, dp, scale)`
#'
#' @details The same set, in the same order, in the summary table and the
#'   paired table. The scale of 100 turns a share into percentage points.
AIRLIFT_PLACES_ROWS <- list(
  list("Critical airlift closing backlog", "closing_backlog_critical", 1L, 1),
  list("Standard airlift closing backlog", "closing_backlog_standard", 1L, 1),
  list("Critical airlift mean wait (days)", "mean_wait_critical", 2L, 1),
  list("Standard airlift mean wait (days)", "mean_wait_standard", 2L, 1),
  list("Critical places departing empty per sortie", "places_empty_critical", 1L, 1),
  list("Standard places departing empty per sortie", "places_empty_standard", 1L, 1),
  list("R2E ICU occupancy (%)", "icu_occupancy", 1L, 100),
  list("R2E holding occupancy (%)", "hold_occupancy", 1L, 100),
  list("Died of wounds awaiting airlift", "dow_awaiting_airlift", 2L, 1),
  list("Died of wounds", "total_dow", 2L, 1),
  list("Role 4 peak census", "role4_peak", 1L, 1)
)

#' Critical-care places sweep table: each response and each route's collapse, by arm
#'
#' @param data_dir The data directory.
#' @param suffix Scenario suffix of the evidence files, `""` for the shipped
#'   configuration or `"_high_intensity"` for the high-intensity set.
#' @return The table lines, one column per arm.
#'
#' @details A route's collapse row counts the campaigns classified collapsed by
#'   the airlift collapse rule, judged against the places that arm's sorties
#'   open on the route, with the exact binomial interval on the rate.
build_airlift_places <- function(data_dir, suffix = "") {
  d <- res_read(res_file("airlift_places/airlift_places_summary", suffix), data_dir)
  co <- res_read(res_file("airlift_places/airlift_places_collapse", suffix), data_dir)
  arms <- unique(d$arm)
  #' One response's row across the arms
  #'
  #' @param r One entry of AIRLIFT_PLACES_ROWS.
  #' @return The row's cells.
  one <- function(r) {
    c(r[[1]], vapply(arms, function(a) {
      x <- d[d$arm == a & d$response == r[[2]], ]
      if (nrow(x) != 1L) stop(sprintf("expected one '%s' row for arm '%s', found %d", r[[2]],
                                      a, nrow(x)), call. = FALSE)
      res_ci(x$mean, x$ci_lower, x$ci_upper, dp = r[[3]], scale = r[[4]], floor0 = TRUE)
    }, character(1)))
  }
  #' One route's collapse count across the arms
  #'
  #' @param label Row label.
  #' @param route Route label in the collapse file.
  #' @return The row's cells.
  collapsed <- function(label, route) {
    c(label, vapply(arms, function(a) {
      x <- co[co$arm == a & co$route == route, ]
      if (nrow(x) != 1L) stop(sprintf("expected one collapse row for arm '%s', route '%s'", a,
                                      route), call. = FALSE)
      sprintf("%d of %d [%.0f%%, %.0f%%]", as.integer(x$n_collapsed), as.integer(x$n_reps),
              100 * x$ci_lower, 100 * x$ci_upper)
    }, character(1)))
  }
  by_key <- stats::setNames(AIRLIFT_PLACES_ROWS, vapply(AIRLIFT_PLACES_ROWS, `[[`, "", 2L))
  rows <- c(
    list(one(by_key$closing_backlog_critical),
         collapsed("Critical airlift campaigns collapsed", "Critical airlift"),
         one(by_key$closing_backlog_standard),
         collapsed("Standard airlift campaigns collapsed", "Standard airlift")),
    lapply(AIRLIFT_PLACES_ROWS[-(1:2)], one)
  )
  header <- c("Response", ifelse(arms == AIRLIFT_PLACES_BASELINE, paste(arms, "(shipped)"),
                                 arms))
  res_table(header, rows)
}

#' Critical-care places sweep table of paired differences against the shipped split
#'
#' @param data_dir The data directory.
#' @param suffix Scenario suffix of the evidence files.
#' @return The table lines, one column per arm other than the shipped one.
build_airlift_places_paired <- function(data_dir, suffix = "") {
  d <- res_read(res_file("airlift_places/airlift_places_paired", suffix), data_dir)
  arms <- unique(d$to)
  rows <- lapply(AIRLIFT_PLACES_ROWS, function(r) {
    c(r[[1]], vapply(arms, function(a) {
      x <- d[d$to == a & d$response == r[[2]], ]
      if (nrow(x) != 1L) stop(sprintf("expected one '%s' paired row for arm '%s', found %d",
                                      r[[2]], a, nrow(x)), call. = FALSE)
      paste0(sprintf("%s [%s, %s]", res_num(x$difference * r[[4]], r[[3]], plus = TRUE),
                     res_num(x$ci_lower * r[[4]], r[[3]], plus = TRUE),
                     res_num(x$ci_upper * r[[4]], r[[3]], plus = TRUE)), res_holm_mark(x))
    }, character(1)))
  })
  res_table(c("Paired difference against the shipped split", arms), rows)
}

#' Rows of the places sweep's Role 4 table: label, response key, decimal places
#'
#' @details `role4_bed_days_all` is not a column of the evidence: it is each
#'   replication's bed-days during the campaign and after it, summed before the
#'   interval is taken.
AIRLIFT_PLACES_ROLE4_ROWS <- list(
  list("Intensive care, closing 90-day mean beds", "role4_icu_closing", 1L),
  list("Holding, closing 90-day mean beds", "role4_hold_closing", 1L),
  list("Total, closing 90-day mean beds", "role4_total_closing", 1L),
  list("Peak beds", "role4_peak", 1L),
  list("Bed-days to day 360", "role4_bed_days", 0L),
  list("Casualties awaiting airlift on day 360", "role4_backlog_end", 1L),
  list("Days after day 360 until the last bed empties", "role4_days_to_empty", 1L),
  list("Bed-days after day 360", "role4_bed_days_after", 0L),
  list("Bed-days in all", "role4_bed_days_all", 0L)
)

#' Critical-care places sweep table of the Role 4 load, by arm
#'
#' @param data_dir The data directory.
#' @param suffix Scenario suffix of the evidence files.
#' @return The table lines, one column per arm.
#'
#' @details Each cell is the mean and Student t interval of the per-replication
#'   values, read from the replications file so that the bed-days during and
#'   after the campaign can be summed within replication. The backlog is flown
#'   out after day 360 at the arm's own interval and split.
build_airlift_places_role4 <- function(data_dir, suffix = "") {
  d <- res_read(res_file("airlift_places/airlift_places_replications", suffix), data_dir)
  d$role4_bed_days_all <- d$role4_bed_days + d$role4_bed_days_after
  arms <- unique(d$arm)
  rows <- lapply(AIRLIFT_PLACES_ROLE4_ROWS, function(r) {
    c(r[[1]], vapply(arms, function(a) {
      x <- d[[r[[2]]]][d$arm == a]
      if (length(x) == 0L || anyNA(x)) {
        stop(sprintf("arm '%s' carries no complete '%s'", a, r[[2]]), call. = FALSE)
      }
      ci <- res_t_interval(x)
      res_ci(ci[["mean"]], ci[["lower"]], ci[["upper"]], dp = r[[3]], big = TRUE,
             floor0 = TRUE)
    }, character(1)))
  })
  header <- c("Role 4", ifelse(arms == AIRLIFT_PLACES_BASELINE, paste(arms, "(shipped)"), arms))
  res_table(header, rows)
}

#' Rows of the triage share sweep tables: label, response key, decimal places, scale
TRIAGE_ROWS <- list(
  list("Wounded in action", "wounded", 1L, 1),
  list("Died of wounds", "total_dow", 2L, 1),
  list("Died of wounds per wounded in action (%)", "dow_per_wounded", 2L, 100),
  list("R2B surgeries", "r2b_surgeries", 1L, 1),
  list("Diverted from R2B, team off shift", "diverted_offshift", 1L, 1),
  list("Diverted from R2B, theatre busy", "diverted_busy", 1L, 1),
  list("R2E first surgeries", "r2e_first_surgeries", 1L, 1),
  list("Time to first incision (hours)", "first_incision_hours", 2L, 1),
  list("Casualties requiring surgery operated on (%)", "surgical_delivery_share", 1L, 100),
  list("R2E theatre mean queue", "theatre_mean_queue", 2L, 1),
  list("R2E post-operative overflow census", "overflow_r2e_post_op", 2L, 1),
  list("R2E holding mean queue", "hold_mean_queue", 2L, 1),
  list("R2E staging overflow census", "overflow_r2e_staging", 2L, 1),
  list("R2E ICU occupancy (%)", "icu_occupancy", 1L, 100),
  list("Returns to duty", "total_rtd", 1L, 1),
  list("Strategic evacuation decisions", "evac_decisions", 1L, 1),
  list("Critical airlift backlog at the close", "critical_backlog", 1L, 1),
  list("Role 4 peak ICU census", "role4_peak_icu", 1L, 1)
)

#' Pools the triage share table classifies, with their row labels
TRIAGE_STABILITY_ROWS <- c(
  "R2E theatre queue, late-half classification" = "R2E operating theatres",
  "R2E post-operative overflow, late-half classification" = "R2E post-operative overflow",
  "R2E holding queue, late-half classification" = "R2E holding beds",
  "R2E staging overflow, late-half classification" = "R2E staging overflow"
)

#' Triage share sweep table: each response and each pool's classification, by arm
#'
#' @param data_dir The data directory.
#' @param suffix Scenario suffix of the evidence files, `""` for the shipped
#'   configuration or `"_high_intensity"` for the high-intensity set.
#' @return The table lines, one column per Priority 1 share, shipped last.
#'
#' @details The split row restates each arm's priority shares, the remainder
#'   divided 20:15 between Priority 2 and Priority 3. The treated-cohort rate is
#'   the mean of the per-replication rates with its Student t interval, and
#'   the post-operative share is that of the arm's expected deaths, both read
#'   from the treated cohort file; the classifications are read from the
#'   stability file the sweep wrote from its own daily series.
build_triage_split <- function(data_dir, suffix = "") {
  d <- res_read(res_file("triage_split/triage_sweep_summary", suffix), data_dir)
  st <- res_read(res_file("triage_split/triage_sweep_stability", suffix), data_dir)
  tc <- res_read(res_file("triage_split/triage_sweep_treated_cohort", suffix), data_dir)
  arms <- unique(d$arm)
  p1 <- as.numeric(sub("^P1 ([0-9]+)%$", "\\1", arms)) / 100
  arms <- arms[order(p1)]
  p1 <- sort(p1)
  #' One response's row across the arms
  #'
  #' @param r A row specification of TRIAGE_ROWS.
  #' @return The row's cells.
  one <- function(r) {
    c(r[[1]], vapply(arms, function(a) {
      x <- d[d$arm == a & d$response == r[[2]], ]
      if (nrow(x) != 1L) stop(sprintf("expected one '%s' row for arm '%s', found %d", r[[2]],
                                      a, nrow(x)), call. = FALSE)
      res_ci(x$mean, x$ci_lower, x$ci_upper, dp = r[[3]], scale = r[[4]], floor0 = TRUE)
    }, character(1)))
  }
  #' One arm's row of the treated cohort file
  #'
  #' @param a Arm label.
  #' @return The row.
  treated <- function(a) {
    x <- tc[tc$arm == a, ]
    if (nrow(x) != 1L) stop(sprintf("expected one treated cohort row for arm '%s', found %d",
                                    a, nrow(x)), call. = FALSE)
    x
  }
  #' One pool's classification row across the arms
  #'
  #' @param label Row label.
  #' @param pool Pool name.
  #' @return The row's cells.
  verdicts <- function(label, pool) {
    c(label, vapply(arms, function(a) {
      r <- st[st$arm == a & st$pool == pool, ]
      if (nrow(r) != 1L) stop(sprintf("expected one stability row for arm '%s', pool '%s'",
                                      a, pool), call. = FALSE)
      res_stability_cell(r)
    }, character(1)))
  }
  split_cells <- vapply(p1, function(p) {
    rest <- 1 - p
    sprintf("%d / %d / %d", round(100 * p), round(100 * rest * 20 / 35),
            round(100 * rest * 15 / 35))
  }, character(1))
  rows <- c(
    list(c("Priority split (%, P1 / P2 / P3)", split_cells)),
    lapply(TRIAGE_ROWS[1:3], one),
    list(c("Treated-cohort died-of-wounds rate",
           vapply(arms, function(a) {
             x <- treated(a)
             sprintf("%.3f%% [%.3f%%, %.3f%%]", 100 * x$rate, 100 * x$ci_lower,
                     100 * x$ci_upper)
           }, character(1))),
         c("Expected deaths accrued after surgery (%)",
           vapply(arms, function(a) sprintf("%.0f%%", 100 * treated(a)$post_op_share),
                  character(1)))),
    lapply(TRIAGE_ROWS[4:9], one),
    lapply(seq_along(TRIAGE_STABILITY_ROWS), function(i) {
      verdicts(names(TRIAGE_STABILITY_ROWS)[i], TRIAGE_STABILITY_ROWS[[i]])
    }),
    lapply(TRIAGE_ROWS[-(1:9)], one)
  )
  shipped <- arms[which.max(p1)]
  header <- c("Response", ifelse(arms == shipped, paste(arms, "(shipped)"), arms))
  res_table(header, rows)
}

#' Triage share sweep table of paired differences against the shipped split
#'
#' @param data_dir The data directory.
#' @param suffix Scenario suffix of the evidence files.
#' @return The table lines, one column per share other than the shipped one, in
#'   ascending order.
build_triage_split_paired <- function(data_dir, suffix = "") {
  d <- res_read(res_file("triage_split/triage_sweep_paired", suffix), data_dir)
  arms <- unique(d$to)
  arms <- arms[order(as.numeric(sub("^P1 ([0-9]+)%$", "\\1", arms)))]
  keep <- TRIAGE_ROWS[vapply(TRIAGE_ROWS, function(r) r[[2]] %in% d$response, logical(1))]
  rows <- lapply(keep, function(r) {
    c(r[[1]], vapply(arms, function(a) {
      x <- d[d$to == a & d$response == r[[2]], ]
      if (nrow(x) != 1L) stop(sprintf("expected one '%s' paired row for arm '%s', found %d",
                                      r[[2]], a, nrow(x)), call. = FALSE)
      paste0(sprintf("%s [%s, %s]", res_num(x$difference * r[[4]], r[[3]], plus = TRUE),
                     res_num(x$ci_lower * r[[4]], r[[3]], plus = TRUE),
                     res_num(x$ci_upper * r[[4]], r[[3]], plus = TRUE)), res_holm_mark(x))
    }, character(1)))
  })
  res_table(c("Paired difference against the shipped split", arms), rows)
}

#' Rows of the post-definitive share sweep tables: label, response key, decimal places, scale
#'
#' @details The same set, in the same order, in the summary table and the paired
#'   table, so a reader finds a response in the same row of both; the paired
#'   table omits a response the sweep does not pair. The scale of 100 turns a
#'   share into percentage points.
POST_DEFINITIVE_ROWS <- list(
  list("Post-definitive ward recoveries", "ward_recoveries", 1L, 1),
  list("Ward recoveries in overflow", "ward_overflow", 1L, 1),
  list("Placed for post-definitive ICU", "post_definitive_icu_n", 1L, 1),
  list("Post-definitive ICU access (%)", "post_definitive_icu_share", 1L, 100),
  list("R2E ICU occupancy (%)", "icu_occupancy", 1L, 100),
  list("R2E ICU mean queue", "icu_mean_queue", 2L, 1),
  list("R2E holding occupancy (%)", "hold_occupancy", 1L, 100),
  list("R2E holding mean queue", "hold_mean_queue", 2L, 1),
  list("Holding bed-days, post-definitive care", "post_definitive_bed_days", 0L, 1),
  list("of which ward recoveries", "ward_bed_days", 0L, 1),
  list("Holding bed-days, in-theatre recovery", "recovery_bed_days", 0L, 1),
  list("Holding bed-days, awaiting airlift", "evacuation_bed_days", 0L, 1),
  list("R2E post-operative overflow census", "overflow_r2e_post_op", 2L, 1),
  list("R2E staging overflow census", "overflow_r2e_staging", 2L, 1),
  list("Post-operative care in a holding bed (%)", "postop_degraded_share", 1L, 100),
  list("R2E theatre entry deferred", "r2e_theatre_deferred", 1L, 1),
  list("Died of wounds", "total_dow", 2L, 1),
  list("Returns to duty", "total_rtd", 1L, 1),
  list("Critical-route evacuation wait (days)", "mean_evac_wait_critical", 2L, 1),
  list("Role 4 peak census", "role4_peak", 1L, 1)
)

#' Pools the post-definitive share table classifies, with their row labels
POST_DEFINITIVE_STABILITY_ROWS <- c(
  "R2E ICU queue, late-half classification" = "R2E intensive care",
  "R2E holding queue, late-half classification" = "R2E holding beds",
  "R2E post-operative overflow, late-half classification" = "R2E post-operative overflow",
  "R2E staging overflow, late-half classification" = "R2E staging overflow"
)

#' The post-definitive share sweep's arms in ascending order of share
#'
#' @param arms Arm labels, as "ICU share 50%".
#' @return The labels sorted by the share they name.
post_definitive_arm_order <- function(arms) {
  arms[order(as.numeric(sub("^ICU share ([0-9]+)%$", "\\1", arms)))]
}

#' Post-definitive share sweep table: each response and each pool's classification, by arm
#'
#' @param data_dir The data directory.
#' @param suffix Scenario suffix of the evidence files, `""` for the shipped
#'   configuration or `"_high_intensity"` for the high-intensity set.
#' @return The table lines, one column per share, shipped last.
#'
#' @details The classifications are read from the stability file the sweep wrote
#'   from its own daily series, in the stability table's words.
build_post_definitive <- function(data_dir, suffix = "") {
  d <- res_read(res_file("post_definitive/post_definitive_sweep_summary", suffix), data_dir)
  st <- res_read(res_file("post_definitive/post_definitive_sweep_stability", suffix), data_dir)
  arms <- post_definitive_arm_order(unique(d$arm))
  #' One response's row across the arms
  #'
  #' @param r A row specification of POST_DEFINITIVE_ROWS.
  #' @return The row's cells.
  one <- function(r) {
    c(r[[1]], vapply(arms, function(a) {
      x <- d[d$arm == a & d$response == r[[2]], ]
      if (nrow(x) != 1L) stop(sprintf("expected one '%s' row for arm '%s', found %d", r[[2]],
                                      a, nrow(x)), call. = FALSE)
      res_ci(x$mean, x$ci_lower, x$ci_upper, dp = r[[3]], scale = r[[4]], floor0 = TRUE)
    }, character(1)))
  }
  #' One pool's classification row across the arms
  #'
  #' @param label Row label.
  #' @param pool Pool name.
  #' @return The row's cells.
  verdicts <- function(label, pool) {
    c(label, vapply(arms, function(a) {
      r <- st[st$arm == a & st$pool == pool, ]
      if (nrow(r) != 1L) stop(sprintf("expected one stability row for arm '%s', pool '%s'",
                                      a, pool), call. = FALSE)
      res_stability_cell(r)
    }, character(1)))
  }
  rows <- c(
    lapply(POST_DEFINITIVE_ROWS[1:14], one),
    lapply(seq_along(POST_DEFINITIVE_STABILITY_ROWS), function(i) {
      verdicts(names(POST_DEFINITIVE_STABILITY_ROWS)[i], POST_DEFINITIVE_STABILITY_ROWS[[i]])
    }),
    lapply(POST_DEFINITIVE_ROWS[-(1:14)], one)
  )
  shipped <- arms[length(arms)]
  header <- c("Response", ifelse(arms == shipped, paste(arms, "(shipped)"), arms))
  res_table(header, rows)
}

#' Post-definitive share sweep table of paired differences against the shipped share
#'
#' @param data_dir The data directory.
#' @param suffix Scenario suffix of the evidence files.
#' @return The table lines, one column per share other than the shipped one, in
#'   ascending order.
build_post_definitive_paired <- function(data_dir, suffix = "") {
  d <- res_read(res_file("post_definitive/post_definitive_sweep_paired", suffix), data_dir)
  arms <- post_definitive_arm_order(unique(d$to))
  keep <- POST_DEFINITIVE_ROWS[vapply(POST_DEFINITIVE_ROWS, function(r) r[[2]] %in% d$response,
                                      logical(1))]
  rows <- lapply(keep, function(r) {
    c(r[[1]], vapply(arms, function(a) {
      x <- d[d$to == a & d$response == r[[2]], ]
      if (nrow(x) != 1L) stop(sprintf("expected one '%s' paired row for arm '%s', found %d",
                                      r[[2]], a, nrow(x)), call. = FALSE)
      paste0(sprintf("%s [%s, %s]", res_num(x$difference * r[[4]], r[[3]], plus = TRUE),
                     res_num(x$ci_lower * r[[4]], r[[3]], plus = TRUE),
                     res_num(x$ci_upper * r[[4]], r[[3]], plus = TRUE)), res_holm_mark(x))
    }, character(1)))
  })
  res_table(c("Paired difference against the shipped share", arms), rows)
}

#' Rows of the forward evacuation delay sweep tables: label, response key, decimal places, scale
#'
#' @details The same set, in the same order, in the summary table and the paired
#'   table; the paired table omits a response the sweep does not pair. The scale
#'   of 100 turns a share into percentage points.
EVAC_DELAY_ROWS <- list(
  list("Mean delay held forward (days)", "mean_delay_days", 2L, 1),
  list("Casualties held forward", "held_forward", 1L, 1),
  list("Died of wounds while held forward", "died_held_forward", 2L, 1),
  list("Died of wounds", "total_dow", 2L, 1),
  list("Died of wounds per wounded in action (%)", "dow_per_wounded", 2L, 100),
  list("Treated-cohort died-of-wounds rate (%)", "treated_dow_rate", 3L, 100),
  list("Time to first incision (hours)", "first_incision_hours", 2L, 1),
  list("Casualties requiring surgery operated on (%)", "surgical_delivery_share", 1L, 100),
  list("R2B surgeries", "r2b_surgeries", 1L, 1),
  list("Diverted from R2B, team off shift", "diverted_offshift", 1L, 1),
  list("Diverted from R2B, theatre busy", "diverted_busy", 1L, 1),
  list("R2E first surgeries", "r2e_first_surgeries", 1L, 1),
  list("R2E theatre mean queue", "theatre_mean_queue", 2L, 1),
  list("R2E post-operative overflow census", "overflow_r2e_post_op", 2L, 1),
  list("R2E holding mean queue", "hold_mean_queue", 2L, 1),
  list("R2E staging overflow census", "overflow_r2e_staging", 2L, 1),
  list("R2E ICU occupancy (%)", "icu_occupancy", 1L, 100),
  list("Returns to duty", "total_rtd", 1L, 1),
  list("PMV ambulance utilisation (%)", "pmv_utilisation", 1L, 100)
)

#' Pools the forward evacuation delay table classifies, with their row labels
EVAC_DELAY_STABILITY_ROWS <- c(
  "R2B theatre queue, late-half classification" = "R2B operating theatres",
  "R2B holding queue, late-half classification" = "R2B holding beds",
  "R2E theatre queue, late-half classification" = "R2E operating theatres",
  "R2E post-operative overflow, late-half classification" = "R2E post-operative overflow",
  "R2E holding queue, late-half classification" = "R2E holding beds",
  "R2E staging overflow, late-half classification" = "R2E staging overflow"
)

#' The forward evacuation delay sweep's arms in ascending order of delay
#'
#' @param arms Arm labels, as "No delay", "6 hours", "1 day" or "7 days".
#' @return The labels sorted by the delay they name.
evac_delay_arm_order <- function(arms) {
  hours <- vapply(arms, function(a) {
    if (a == "No delay") return(0)
    n <- as.numeric(sub(" (hours?|days?)$", "", a))
    if (grepl(" hours?$", a)) n else 24 * n
  }, numeric(1))
  arms[order(hours)]
}

#' Forward evacuation delay sweep table: each response and each pool's classification, by arm
#'
#' @param data_dir The data directory.
#' @param suffix Scenario suffix of the evidence files, `""` for the shipped
#'   configuration or `"_high_intensity"` for the high-intensity set.
#' @return The table lines, one column per delay, the shipped configuration first.
#'
#' @details The classifications are read from the stability file the sweep wrote
#'   from its own daily series, in the stability table's words.
build_evac_delay <- function(data_dir, suffix = "") {
  d <- res_read(res_file("evac_delay/evac_delay_sweep_summary", suffix), data_dir)
  st <- res_read(res_file("evac_delay/evac_delay_sweep_stability", suffix), data_dir)
  arms <- evac_delay_arm_order(unique(d$arm))
  #' One response's row across the arms
  #'
  #' @param r A row specification of EVAC_DELAY_ROWS.
  #' @return The row's cells.
  one <- function(r) {
    c(r[[1]], vapply(arms, function(a) {
      x <- d[d$arm == a & d$response == r[[2]], ]
      if (nrow(x) != 1L) stop(sprintf("expected one '%s' row for arm '%s', found %d", r[[2]],
                                      a, nrow(x)), call. = FALSE)
      res_ci(x$mean, x$ci_lower, x$ci_upper, dp = r[[3]], scale = r[[4]], floor0 = TRUE)
    }, character(1)))
  }
  #' One pool's classification row across the arms
  #'
  #' @param label Row label.
  #' @param pool Pool name.
  #' @return The row's cells.
  verdicts <- function(label, pool) {
    c(label, vapply(arms, function(a) {
      r <- st[st$arm == a & st$pool == pool, ]
      if (nrow(r) != 1L) stop(sprintf("expected one stability row for arm '%s', pool '%s'",
                                      a, pool), call. = FALSE)
      res_stability_cell(r)
    }, character(1)))
  }
  rows <- c(
    lapply(EVAC_DELAY_ROWS[1:12], one),
    lapply(seq_along(EVAC_DELAY_STABILITY_ROWS), function(i) {
      verdicts(names(EVAC_DELAY_STABILITY_ROWS)[i], EVAC_DELAY_STABILITY_ROWS[[i]])
    }),
    lapply(EVAC_DELAY_ROWS[-(1:12)], one)
  )
  header <- c("Response", ifelse(arms == "No delay", paste(arms, "(shipped)"), arms))
  res_table(header, rows)
}

#' Forward evacuation delay sweep table of paired differences against no delay
#'
#' @param data_dir The data directory.
#' @param suffix Scenario suffix of the evidence files.
#' @return The table lines, one column per delay, in ascending order.
build_evac_delay_paired <- function(data_dir, suffix = "") {
  d <- res_read(res_file("evac_delay/evac_delay_sweep_paired", suffix), data_dir)
  arms <- evac_delay_arm_order(unique(d$to))
  keep <- EVAC_DELAY_ROWS[vapply(EVAC_DELAY_ROWS, function(r) r[[2]] %in% d$response,
                                 logical(1))]
  rows <- lapply(keep, function(r) {
    c(r[[1]], vapply(arms, function(a) {
      x <- d[d$to == a & d$response == r[[2]], ]
      if (nrow(x) != 1L) stop(sprintf("expected one '%s' paired row for arm '%s', found %d",
                                      r[[2]], a, nrow(x)), call. = FALSE)
      paste0(sprintf("%s [%s, %s]", res_num(x$difference * r[[4]], r[[3]], plus = TRUE),
                     res_num(x$ci_lower * r[[4]], r[[3]], plus = TRUE),
                     res_num(x$ci_upper * r[[4]], r[[3]], plus = TRUE)), res_holm_mark(x))
    }, character(1)))
  })
  res_table(c("Paired difference against no delay", arms), rows)
}

#' Arms of the Okinawa flow and capacity experiment, in the order measured
#'
#' @details Written out rather than read from R/okinawa_flow.R so that this file
#'   stays base R and independent of the model; `tests/checks/check_okinawa_flow.R`
#'   holds the two lists equal through the evidence it reads.
OKINAWA_FLOW_ARM_ORDER <- c(
  "Shipped", "Daily sorties", "Daily, beds x4", "Daily, beds x4, surgery x2",
  "Daily, beds x4, single-stage", "Daily, beds x4, single-stage, R2E sections 2",
  "Daily, every establishment x8"
)

#' Responses of the Okinawa flow experiment's main table, as label, response,
#' decimal places and scale
OKINAWA_FLOW_ROWS <- list(
  list("Treated-cohort rate, 360 days (%)", "treated_dow_rate", 2L, 100),
  list("Died of wounds, 360 days", "total_dow", 1L, 1),
  list("Treated casualties died awaiting airlift", "dow_awaiting_airlift", 1L, 1),
  list("R2E theatre mean queue", "theatre_mean_queue", 2L, 1),
  list("R2E post-operative overflow census", "overflow_r2e_post_op", 2L, 1),
  list("R2E holding mean queue", "hold_mean_queue", 2L, 1)
)

#' Okinawa flow and capacity table: each arm's rate at both horizons and its R2E state
#'
#' @param data_dir The data directory.
#' @return The table lines, one row per arm in OKINAWA_FLOW_ARM_ORDER.
#'
#' @details The 82-day rate is the anchor protocol's pooled rate and the
#'   360-day columns the sustained protocol's means; the R2E theatre queue's
#'   classification is read from the stability file the experiment wrote from
#'   its own daily series.
build_okinawa_flow <- function(data_dir) {
  anchor <- res_read("okinawa_flow/okinawa_flow_anchor_summary.csv", data_dir)
  d <- res_read("okinawa_flow/okinawa_flow_summary.csv", data_dir)
  st <- res_read("okinawa_flow/okinawa_flow_stability.csv", data_dir)
  rows <- lapply(OKINAWA_FLOW_ARM_ORDER, function(a) {
    an <- anchor[anchor$arm == a, ]
    if (nrow(an) != 1L) stop(sprintf("expected one anchor row for arm '%s'", a), call. = FALSE)
    cells <- vapply(OKINAWA_FLOW_ROWS, function(r) {
      x <- d[d$arm == a & d$response == r[[2]], ]
      if (nrow(x) != 1L) stop(sprintf("expected one '%s' row for arm '%s', found %d", r[[2]],
                                      a, nrow(x)), call. = FALSE)
      res_ci(x$mean, x$ci_lower, x$ci_upper, dp = r[[3]], scale = r[[4]], floor0 = TRUE)
    }, character(1))
    s <- st[st$arm == a & st$pool == "R2E operating theatres", ]
    if (nrow(s) != 1L) stop(sprintf("expected one theatre stability row for arm '%s'", a),
                            call. = FALSE)
    c(a, res_ci(an$rate, an$ci_lower, an$ci_upper, dp = 2L, scale = 100, floor0 = TRUE),
      cells, res_stability_cell(s))
  })
  header <- c("Arm", "Treated-cohort rate, 82 days (%)",
              vapply(OKINAWA_FLOW_ROWS, `[[`, character(1), 1L),
              "R2E theatre queue, late-half classification")
  res_table(header, rows)
}

#' Okinawa flow and capacity table of paired differences against the shipped arm
#'
#' @param data_dir The data directory.
#' @return The table lines, one row per arm other than the shipped one.
build_okinawa_flow_paired <- function(data_dir) {
  d <- res_read("okinawa_flow/okinawa_flow_paired.csv", data_dir)
  keep <- OKINAWA_FLOW_ROWS[vapply(OKINAWA_FLOW_ROWS, function(r) r[[2]] %in% d$response,
                                   logical(1))]
  rows <- lapply(setdiff(OKINAWA_FLOW_ARM_ORDER, "Shipped"), function(a) {
    c(a, vapply(keep, function(r) {
      x <- d[d$to == a & d$response == r[[2]], ]
      if (nrow(x) != 1L) stop(sprintf("expected one '%s' paired row for arm '%s', found %d",
                                      r[[2]], a, nrow(x)), call. = FALSE)
      paste0(sprintf("%s [%s, %s]", res_num(x$difference * r[[4]], r[[3]], plus = TRUE),
                     res_num(x$ci_lower * r[[4]], r[[3]], plus = TRUE),
                     res_num(x$ci_upper * r[[4]], r[[3]], plus = TRUE)), res_holm_mark(x))
    }, character(1)))
  })
  res_table(c("Paired difference against the shipped arm",
              vapply(keep, `[[`, character(1), 1L)), rows)
}

#' Arms of the damage control rate sweep, in ascending order of the rate
#'
#' @details Written out rather than read from R/dcs_rate_sweep.R so that this
#'   file stays base R and independent of the model;
#'   `tests/checks/check_dcs_rate_sweep.R` holds the two lists equal through the
#'   evidence it reads.
DCS_RATE_ARM_ORDER <- c("Single-stage only", "Half the shipped rates", "Shipped",
                        "All damage control")

#' Responses of the damage control rate sweep's table, as label, response,
#' decimal places and scale
DCS_RATE_ROWS <- list(
  list("Damage control share (%)", "dcs_share", 1L, 100),
  list("R2E first surgeries", "r2e_first_surgeries", 1L, 1),
  list("R2E second surgeries", "r2e_second_surgeries", 1L, 1),
  list("Died of wounds", "total_dow", 2L, 1),
  list("Treated-cohort died-of-wounds rate (%)", "treated_dow_rate", 3L, 100),
  list("Time to first incision (hours)", "first_incision_hours", 2L, 1),
  list("R2E theatre mean queue", "theatre_mean_queue", 2L, 1),
  list("R2E post-operative overflow census", "overflow_r2e_post_op", 2L, 1),
  list("R2E holding mean queue", "hold_mean_queue", 2L, 1),
  list("R2E ICU occupancy (%)", "icu_occupancy", 1L, 100),
  list("Returns to duty", "total_rtd", 1L, 1)
)

#' Pools whose classification the damage control rate sweep's table prints
DCS_RATE_STABILITY_ROWS <- c(
  "R2E theatre queue, late-half classification" = "R2E operating theatres",
  "R2E post-operative overflow, late-half classification" = "R2E post-operative overflow",
  "R2E holding queue, late-half classification" = "R2E holding beds"
)

#' Damage control rate sweep table: each response and each pool's classification, by arm
#'
#' @param data_dir The data directory.
#' @param suffix Scenario suffix of the evidence files, `""` for the shipped
#'   configuration or `"_high_intensity"` for the high-intensity set.
#' @return The table lines, one column per arm in ascending order of the rate.
build_dcs_rate <- function(data_dir, suffix = "") {
  d <- res_read(res_file("dcs_rate/dcs_rate_sweep_summary", suffix), data_dir)
  st <- res_read(res_file("dcs_rate/dcs_rate_sweep_stability", suffix), data_dir)
  arms <- DCS_RATE_ARM_ORDER
  rows <- c(
    lapply(DCS_RATE_ROWS, function(r) {
      c(r[[1]], vapply(arms, function(a) {
        x <- d[d$arm == a & d$response == r[[2]], ]
        if (nrow(x) != 1L) stop(sprintf("expected one '%s' row for arm '%s', found %d", r[[2]],
                                        a, nrow(x)), call. = FALSE)
        res_ci(x$mean, x$ci_lower, x$ci_upper, dp = r[[3]], scale = r[[4]], floor0 = TRUE)
      }, character(1)))
    }),
    lapply(seq_along(DCS_RATE_STABILITY_ROWS), function(i) {
      pool <- DCS_RATE_STABILITY_ROWS[[i]]
      c(names(DCS_RATE_STABILITY_ROWS)[i], vapply(arms, function(a) {
        r <- st[st$arm == a & st$pool == pool, ]
        if (nrow(r) != 1L) stop(sprintf("expected one stability row for arm '%s', pool '%s'",
                                        a, pool), call. = FALSE)
        res_stability_cell(r)
      }, character(1)))
    })
  )
  res_table(c("Response", ifelse(arms == "Shipped", "Shipped rates", arms)), rows)
}

#' Damage control rate sweep table of paired differences against the shipped rates
#'
#' @param data_dir The data directory.
#' @param suffix Scenario suffix of the evidence files.
#' @return The table lines, one column per arm other than the shipped one.
build_dcs_rate_paired <- function(data_dir, suffix = "") {
  d <- res_read(res_file("dcs_rate/dcs_rate_sweep_paired", suffix), data_dir)
  arms <- setdiff(DCS_RATE_ARM_ORDER, "Shipped")
  keep <- DCS_RATE_ROWS[vapply(DCS_RATE_ROWS, function(r) r[[2]] %in% d$response, logical(1))]
  rows <- lapply(keep, function(r) {
    c(r[[1]], vapply(arms, function(a) {
      x <- d[d$to == a & d$response == r[[2]], ]
      if (nrow(x) != 1L) stop(sprintf("expected one '%s' paired row for arm '%s', found %d",
                                      r[[2]], a, nrow(x)), call. = FALSE)
      paste0(sprintf("%s [%s, %s]", res_num(x$difference * r[[4]], r[[3]], plus = TRUE),
                     res_num(x$ci_lower * r[[4]], r[[3]], plus = TRUE),
                     res_num(x$ci_upper * r[[4]], r[[3]], plus = TRUE)), res_holm_mark(x))
    }, character(1)))
  })
  res_table(c("Paired difference against the shipped rates", arms), rows)
}

#' The two R2B holding sweep tables
#'
#' @param data_dir The data directory.
#' @param axis `"beds"` for the establishment axis, `"threshold"` for the threshold axis.
#' @param suffix Scenario suffix of the evidence file, `""` for the shipped configuration.
#' @return The table lines.
build_hold_threshold <- function(data_dir, axis, suffix = "") {
  d <- res_read(res_file("sweeps/r2b_hold_threshold_sweep", suffix), data_dir)
  #' One establishment row of the hold sweep grid
  #'
  #' @param beds Holding beds per unit.
  #' @param days Evacuation threshold in days.
  #' @return A one-row data frame.
  pick <- function(beds, days) d[d$hold_beds == beds & d$evac_threshold_days == days, ]
  #' One row of the hold sweep table
  #'
  #' @param label The row label.
  #' @param x A value or row.
  #' @return The row's cells.
  row <- function(label, x) {
    c(label, res_ci(x$mean_r2b_hold_q, x$ci_lower_r2b_hold_q, x$ci_upper_r2b_hold_q, 2L,
                    floor0 = TRUE),
      sprintf("%.1f%% [%.1f, %.1f]", 100 * x$mean_r2b_hold_util, 100 * x$ci_lower_r2b_hold_util,
              100 * x$ci_upper_r2b_hold_util),
      res_ci(x$mean_overflow_r2b_reception, x$ci_lower_overflow_r2b_reception,
             x$ci_upper_overflow_r2b_reception, 3L, floor0 = TRUE),
      res_ci(x$mean_r2e_hold_q, x$ci_lower_r2e_hold_q, x$ci_upper_r2e_hold_q, 3L, floor0 = TRUE),
      res_ci(x$mean_overflow_r2e_post_op, x$ci_lower_overflow_r2e_post_op,
             x$ci_upper_overflow_r2e_post_op, 2L, floor0 = TRUE),
      res_ci(x$mean_rtd, x$ci_lower_rtd, x$ci_upper_rtd, 0L, floor0 = TRUE),
      res_ci(x$mean_dow, x$ci_lower_dow, x$ci_upper_dow, 1L, floor0 = TRUE))
  }
  tail_header <- c("R2B hold mean queue", "R2B hold utilisation",
                   "R2B reception overflow census", "R2E hold mean queue",
                   "R2E post-operative overflow census", "Returns to duty", "Deaths of wounds")
  if (axis == "beds") {
    rows <- lapply(c(5, 7, 10), function(b) {
      row(if (b == 5) "5 (shipped)" else as.character(b), pick(b, 0))
    })
    res_table(c("R2B holding beds per unit", tail_header), rows)
  } else {
    labels <- c("Disabled (shipped)", "1 day", "3 days", "5 days (mode)", "7 days")
    rows <- Map(function(days, label) row(label, pick(5, days)), c(0, 1, 3, 5, 7), labels)
    res_table(c("Evacuation threshold", tail_header), rows)
  }
}

#' R2B pre-open hold window table
#'
#' @param data_dir The data directory.
#' @param suffix Scenario suffix of the evidence files, `""` for the shipped configuration.
#' @return The table lines.
build_hold_window <- function(data_dir, suffix = "") {
  s <- res_read(res_file("hold_window/hold_window_summary", suffix), data_dir)
  p <- res_read(res_file("hold_window/hold_window_paired", suffix), data_dir)
  spec <- list(c("Casualties held at R2B", "held_r2b"), c("R2B surgeries", "r2b_surgeries"),
               c("Diverted, team off shift", "diverted_offshift"),
               c("Diverted, theatre busy", "diverted_busy"),
               c("R2E first surgeries", "r2e_first_surgeries"),
               c("R2E theatre entry deferred", "r2e_theatre_deferred"),
               c("Died of wounds per run", "total_dow"), c("Total casualties", "total_casualties"))
  rows <- lapply(spec, function(r) {
    a <- s[s$response == r[2] & s$window_min == 0, "mean"]
    b <- s[s$response == r[2] & s$window_min == 60, "mean"]
    d <- p[p$response == r[2], ]
    c(r[1], res_num(a, 2L), res_num(b, 2L),
      paste0(sprintf("%s [%s, %s]", res_num(d$difference, 2L, plus = TRUE),
                     res_num(d$ci_lower, 2L, plus = TRUE), res_num(d$ci_upper, 2L, plus = TRUE)),
             res_holm_mark(d)))
  })
  res_table(c("Measure", "Window 0", "Window 60 min", "Difference"), rows, rule = "spaced")
}

#' Transport fleet-size sweep tables
#'
#' @param data_dir The data directory.
#' @param high Whether to build the high-intensity table.
#' @return The table lines.
build_transport <- function(data_dir, high = FALSE) {
  file <- if (high) {
    "sweeps/transport_capacity_by_fleet_size_high_intensity.csv"
  } else {
    "sweeps/transport_capacity_by_fleet_size.csv"
  }
  d <- res_read(file, data_dir)
  #' One transport queue cell
  #'
  #' @param x A value or row.
  #' @return The cell text.
  fmt <- function(x) {
    sprintf("%.4f [%.4f, %.4f]", x$mean_q, max(x$ci_lower_q, 0), x$ci_upper_q)
  }
  rows <- lapply(1:5, function(q) {
    a <- d[d$vehicle == "PMVAmb" & d$qty == q, ]
    t <- d[d$vehicle == "HX240M" & d$qty == q, ]
    label <- if (q == 3) "3 (current ambulance)" else if (q == 4) "4 (current truck)" else
      as.character(q)
    c(label, fmt(a), if (nrow(t)) fmt(t) else "not swept")
  })
  res_table(c("Fleet size", "Ambulance mean queue", "Truck mean queue"), rows)
}

#' Transport holder queue and utilisation table
#'
#' @param data_dir The data directory.
#' @return The table lines.
#'
#' @details One row per holder, the shared brigade fleets then the facility's
#'   integral evacuation elements, each with its closing-window mean queue and
#'   utilisation at both intensities. Utilisation is a share, so its interval
#'   is clamped to the zero to 100% it can take; the queue's lower bound is
#'   clamped at zero as in the other pool tables.
build_transport_holders <- function(data_dir) {
  d <- res_read("scenarios/scenario_transport_holders.csv", data_dir)
  #' One utilisation cell, as a percentage with its clamped interval
  #'
  #' @param x A row of the summary.
  #' @return The cell text.
  util <- function(x) {
    sprintf("%.1f%% [%.1f%%, %.1f%%]", 100 * x$util_mean,
            100 * max(x$util_ci_lower, 0), 100 * min(x$util_ci_upper, 1))
  }
  rows <- lapply(unique(d$holder), function(h) {
    x <- lapply(SCENARIO_PROFILES, function(p) d[d$holder == h & d$scenario == p, ])
    c(h, if (x[[1]]$kind == "shared") "Shared" else "Integral",
      unlist(lapply(x, function(r) {
        c(res_ci(r$q_mean, r$q_ci_lower, r$q_ci_upper, 3L, floor0 = TRUE), util(r))
      })))
  })
  res_table(c("Holder", "Asset", "Moderate intensity mean queue",
              "Moderate intensity utilisation", "High intensity mean queue",
              "High intensity utilisation"), rows)
}

#' Forward holding frontier table
#'
#' @param data_dir The data directory.
#' @param suffix File suffix selecting the scenario's copy, `"_high_intensity"` for
#'   the high-intensity measurement.
#' @return The table lines.
build_forward_hold <- function(data_dir, suffix = "") {
  d <- res_read(paste0("sweeps/", res_file("r2b_forward_hold_frontier", suffix)), data_dir)
  rows <- lapply(seq_len(nrow(d)), function(i) {
    x <- d[i, ]
    c(x$arm,
      res_ci(x$mean_overflow_r2e_post_op, x$ci_lower_overflow_r2e_post_op,
             x$ci_upper_overflow_r2e_post_op, 2L, floor0 = TRUE),
      sprintf("%.1f%%", 100 * x$mean_r2b_icu_util), sprintf("%.1f%%", 100 * x$mean_r2e_icu_util),
      sprintf("%.1f [%.1f, %.1f]", 100 * x$mean_pd_icu_share, 100 * x$ci_lower_pd_icu_share,
              100 * x$ci_upper_pd_icu_share),
      res_ci(x$mean_dow, x$ci_lower_dow, x$ci_upper_dow, 2L))
  })
  res_table(c("Forward holding rule", "R2E post-operative overflow census", "R2B ICU utilisation",
              "R2E ICU utilisation", "Post-definitive care in ICU", "Died of wounds per run"), rows)
}

#' Evacuation policy sweep table
#'
#' @param data_dir The data directory.
#' @return The table lines.
build_policy <- function(data_dir) {
  d <- res_read("policy/policy_sweep.csv", data_dir)
  arms <- lapply(c(15, 21, 30, 45, 60), function(p) list(policy_days = p))
  rows <- list(
    list("R2E hold occupancy (%)", "hold_occupancy", 1L, 100),
    list("R2E hold mean queue", "hold_mean_queue", 2L, 1),
    list("R2E ICU occupancy (%)", "icu_occupancy", 1L, 100),
    list("R2E post-operative overflow census", "overflow_r2e_post_op", 2L, 1),
    list("R2E staging overflow census", "overflow_r2e_staging", 1L, 1),
    list("Post-definitive ICU access (%)", "post_definitive_icu_share", 1L, 100),
    list("In-theatre share (%)", "in_theatre_share", 1L, 100),
    list("Returns to duty", "total_rtd", 1L, 1),
    list("Died of wounds", "total_dow", 2L, 1),
    list("Never evacuated by horizon", "never_evacuated", 1L, 1),
    list("Mean evacuation wait (d)", "mean_evac_wait_days", 2L, 1),
    list("Role 4 peak beds", "role4_peak", 1L, 1)
  )
  res_sweep_table(d, c("Response", "15 d", "21 d (shipped)", "30 d", "45 d", "60 d"), arms, rows)
}

#' R2E holding establishment sweep table
#'
#' @param data_dir The data directory.
#' @return The table lines.
build_establishment <- function(data_dir) {
  d <- res_read("policy/establishment_sweep.csv", data_dir)
  arms <- lapply(c(30, 45, 60, 90), function(b) list(hold_beds = b))
  rows <- list(
    list("R2E hold occupancy (%)", "hold_occupancy", 1L, 100),
    list("R2E hold mean queue", "hold_mean_queue", 2L, 1),
    list("R2E post-operative overflow census", "overflow_r2e_post_op", 2L, 1),
    list("R2E staging overflow census", "overflow_r2e_staging", 1L, 1),
    list("Post-definitive ICU access (%)", "post_definitive_icu_share", 1L, 100),
    list("In-theatre share (%)", "in_theatre_share", 1L, 100),
    list("Returns to duty", "total_rtd", 1L, 1),
    list("Died of wounds", "total_dow", 1L, 1),
    list("Never evacuated by horizon", "never_evacuated", 1L, 1),
    list("Role 4 peak beds", "role4_peak", 1L, 1)
  )
  header <- c("Response", "30 beds (shipped)", "45 beds", "60 beds", "90 beds")
  res_sweep_table(d, header, arms, rows)
}

#' Smallest late drift per block, as a share of a pool's level, read as growth
#'
#' @details The one percent per 30-day block `STABILITY_DRIFT_THRESHOLD`
#'   (R/long_horizon.R) holds, restated because this module is independent of
#'   every other.
RES_DRIFT_THRESHOLD <- 0.01

#' Level columns of the three R2E pools whose trend a policy replication records
RES_TREND_LEVELS <- c(hold = "hold_mean_queue", post_op = "overflow_r2e_post_op",
                      staging = "overflow_r2e_staging")

#' Whether one R2E pool is still growing across the replications of one cell
#'
#' @param x Per-replication policy responses of one cell, carrying
#'   `slope_<stem>` (policy_pool_trends(), R/policy_sweep.R) and the pool's
#'   closing level.
#' @param stem One of the names of `RES_TREND_LEVELS`.
#' @return TRUE where the cell's mean late-half slope is positive with a 95%
#'   interval excluding zero and a drift of at least `RES_DRIFT_THRESHOLD` of
#'   the pool's closing level per 30-day block.
#'
#' @details The rule classify_stability() applies to a pool's block means
#'   across replications, read from the per-replication slopes: the mean of
#'   those slopes is the slope of the mean series, the replications sharing one
#'   design. A cell is judged as a whole rather than by requiring every
#'   replication to pass, a single campaign's late-half fit flagging growth by
#'   chance in a few replications of thirty even where the pool holds.
res_pool_growing <- function(x, stem) {
  slope <- x[[paste0("slope_", stem)]]
  ci <- res_t_interval(slope)
  level <- max(abs(mean(x[[RES_TREND_LEVELS[[stem]]]])), .Machine$double.eps)
  ci[["lower"]] > 0 && ci[["mean"]] * LOAD_BLOCK_DAYS / level >= RES_DRIFT_THRESHOLD
}

#' Whether a cell held the R2E pools
#'
#' @param x Per-replication policy responses of one cell.
#' @return TRUE where none of the holding queue, the post-operative overflow
#'   census and the staging overflow census is still growing across the cell
#'   (res_pool_growing()).
#'
#' @details A pool holds when its late-half trend is not rising, the rule the
#'   sustained-operations protocol applies to every pool; a level threshold has
#'   no gap behind it in these measures, which are spread continuously.
res_cell_holds <- function(x) {
  !any(vapply(names(RES_TREND_LEVELS), function(stem) res_pool_growing(x, stem), logical(1)))
}

#' Evacuation policy by R2E holding establishment grid
#'
#' @param data_dir The data directory.
#' @param stem Stem of the grid's evidence files under `data/policy/`.
#' @return The table lines: one row per policy and establishment.
build_policy_grid <- function(data_dir, stem) {
  d <- res_read(paste0("policy/", stem, ".csv"), data_dir)
  keys <- unique(d[, c("policy_days", "hold_beds")])
  keys <- keys[order(keys$policy_days, keys$hold_beds), ]
  cols <- list(list("hold_mean_queue", 1L), list("overflow_r2e_post_op", 1L),
               list("total_rtd", 1L), list("total_dow", 1L),
               list("never_evacuated", 1L), list("role4_peak", 1L))
  rows <- lapply(seq_len(nrow(keys)), function(i) {
    cells <- vapply(cols, function(cl) {
      x <- res_row(d, cl[[1]], policy_days = keys$policy_days[i], hold_beds = keys$hold_beds[i])
      res_ci(x$mean, x$ci_lower, x$ci_upper, dp = cl[[2]], big = TRUE, floor0 = TRUE)
    }, character(1))
    c(sprintf("%d d, %d beds", keys$policy_days[i], keys$hold_beds[i]), cells)
  })
  res_table(c("Policy and holding beds", "R2E hold mean queue",
              "R2E post-operative overflow census",
              "Returns to duty", "Died of wounds", "Never evacuated by horizon",
              "Role 4 peak beds"), rows)
}

#' Replications holding each R2E pool, by grid cell
#'
#' @param data_dir The data directory.
#' @param stem Stem of the grid's evidence files under `data/policy/`.
#' @return The table lines: for each policy and establishment, the replications of
#'   the campaign's thirty in which the holding queue, the post-operative
#'   overflow census, both, and the staging overflow census were not still
#'   growing over the late half of the campaign, and whether the cell as a
#'   whole holds the R2E pools (res_cell_holds()).
build_policy_grid_stability <- function(data_dir, stem) {
  r <- res_read(paste0("policy/", stem, "_replications.csv"), data_dir)
  keys <- unique(r[, c("policy_days", "hold_beds")])
  keys <- keys[order(keys$policy_days, keys$hold_beds), ]
  rows <- lapply(seq_len(nrow(keys)), function(i) {
    x <- r[r$policy_days == keys$policy_days[i] & r$hold_beds == keys$hold_beds[i], ]
    hold <- !x$growing_hold
    post_op <- !x$growing_post_op
    staging <- !x$growing_staging
    c(sprintf("%d d, %d beds", keys$policy_days[i], keys$hold_beds[i]),
      sprintf("%d of %d", sum(hold), nrow(x)), sprintf("%d of %d", sum(post_op), nrow(x)),
      sprintf("%d of %d", sum(hold & post_op), nrow(x)), sprintf("%d of %d", sum(staging), nrow(x)),
      if (res_cell_holds(x)) "all hold" else "at least one growing")
  })
  res_table(c("Policy and holding beds", "Holding queue not growing",
              "Post-operative overflow not growing", "Both not growing",
              "Staging overflow not growing", "R2E pools across the cell"), rows)
}

#' Paired differences against the shipped policy and establishment, by grid cell
#'
#' @param data_dir The data directory.
#' @param stem Stem of the grid's evidence files under `data/policy/`.
#' @return The table lines: for each grid cell other than the baseline, the paired
#'   difference in returns to duty, died of wounds and Role 4 peak beds with its
#'   95% interval.
build_policy_grid_paired <- function(data_dir, stem) {
  d <- res_read(paste0("policy/", stem, "_paired.csv"), data_dir)
  arms <- unique(d$to)
  pol <- as.integer(sub("d_.*", "", arms))
  bed <- as.integer(sub(".*_([0-9]+)b$", "\\1", arms))
  arms <- arms[order(pol, bed)]
  cols <- c("total_rtd", "total_dow", "role4_peak")
  rows <- lapply(arms, function(a) {
    cells <- vapply(cols, function(cl) {
      x <- d[d$to == a & d$response == cl, ]
      stopifnot(nrow(x) == 1L)
      paste0(sprintf("%s [%s, %s]", res_num(x$difference, 1L, TRUE, TRUE),
                     res_num(x$ci_lower, 1L, TRUE, TRUE), res_num(x$ci_upper, 1L, TRUE, TRUE)),
             res_holm_mark(x))
    }, character(1))
    c(sprintf("%s d, %s beds", sub("d_.*", "", a), sub(".*_([0-9]+)b$", "\\1", a)), cells)
  })
  res_table(c("Policy and holding beds", "Returns to duty", "Died of wounds",
              "Role 4 peak beds"), rows)
}

#' Forward surgical saturation release sweep table
#'
#' @param data_dir The data directory.
#' @param suffix Scenario suffix of the evidence file, `""` for the shipped configuration.
#' @return The table lines.
build_saturation <- function(data_dir, suffix = "") {
  d <- res_read(res_file("policy/saturation_sweep", suffix), data_dir)
  thresholds <- c(0, 1, 2, 3, 5, 8, 12, 16, 24)
  arms <- lapply(thresholds, function(t) list(saturation_threshold = t))
  rows <- list(
    list("Theatre mean queue", "theatre_mean_queue", 2L, 1),
    list("Released with repair outstanding", "released_unrepaired", 1L, 1),
    list("Role 4 operations owed", "role4_operations", 1L, 1),
    list("Post-definitive ICU access (%)", "post_definitive_icu_share", 1L, 100),
    list("Died of wounds", "total_dow", 1L, 1),
    list("Returns to duty", "total_rtd", 1L, 1)
  )
  header <- c("Response", "0 (disabled)", "1", "2 (shipped)",
              as.character(thresholds[4:9]))
  res_sweep_table(d, header, arms, rows)
}

#' Casualty surge event stress test table
#'
#' @param data_dir The data directory.
#' @param suffix Scenario suffix of the evidence files, `""` for the shipped configuration.
#' @return The table lines.
build_casualty_surge <- function(data_dir, suffix = "") {
  cnt <- res_read(res_file("casualty_surge/casualty_surge_count_summary", suffix), data_dir)
  dow <- res_read(res_file("casualty_surge/casualty_surge_dow_summary", suffix), data_dir)
  rep <- res_read(res_file("casualty_surge/casualty_surge_replications", suffix), data_dir)
  #' Mean total casualties of one arm
  #'
  #' @param r A response key.
  #' @return The mean.
  tot <- function(r) cnt[cnt$rate_per_day == r & cnt$response == "total_casualties", "mean"]
  ev <- cnt[cnt$rate_per_day == 0.2 & cnt$response == "n_events", "mean"]
  range_ev <- range(rep$n_events[rep$rate_per_day == 0.2])
  #' Pooled died-of-wounds rate cell of one arm and origin
  #'
  #' @param r A response key.
  #' @param o An origin.
  #' @return The cell text.
  pct <- function(r, o) {
    x <- dow[abs(dow$rate_per_day - r) < 1e-9 & dow$origin == o, ]
    sprintf("%.2f%% [%.2f%%, %.2f%%]", 100 * x$rate, 100 * x$ci_lower, 100 * x$ci_upper)
  }
  events <- sprintf("%s (range %d\u2013%d)", res_num(ev, 2L), range_ev[1], range_ev[2])
  rows <- list(
    c("Average total casualties/run", res_num(tot(0), 1L), res_num(tot(0.2), 1L)),
    c("Average events/run", "0", events),
    c("Died-of-wounds rate, ordinary casualties", pct(0, "ordinary"), pct(0.2, "ordinary")),
    c("Died-of-wounds rate, event casualties", "not applicable", pct(0.2, "event"))
  )
  res_table(c("Metric", "No events injected", "Events injected"), rows)
}

#' Peak responses of the casualty surge event size table, by column label
#'
#' @details Each is the index of its pool in `TIME_SERIES_POOLS`
#'   (R/analysis_time_series.R), the order `peak_queue_<n>` is written in by
#'   reduce_casualty_surge_size_replication(); an overflow point's peak is its
#'   census.
SURGE_SIZE_PEAKS <- c("Peak R2B holding queue" = 2L, "Peak R2E theatre queue" = 3L,
                      "Peak R2E post-operative overflow census" = 4L,
                      "Peak R2E holding queue" = 5L, "Peak R2E staging overflow census" = 6L)

#' Casualty surge event size sweep table
#'
#' @param data_dir The data directory.
#' @param suffix Scenario suffix of the evidence file, `""` for the shipped configuration.
#' @return The table lines.
#'
#' @details One row per swept event size, the no-event arm first. Peak queues
#'   are the largest four-hour mean queue of each pool over the campaign.
build_casualty_surge_size <- function(data_dir, suffix = "") {
  d <- res_read(res_file("casualty_surge/casualty_surge_size_summary", suffix), data_dir)
  d <- d[order(d$size), ]
  #' Pooled died-of-wounds rate cell with its exact interval
  #'
  #' @param r Rate.
  #' @param lo Lower bound.
  #' @param hi Upper bound.
  #' @return The cell text.
  pct <- function(r, lo, hi) {
    ifelse(is.na(r), "not applicable",
           sprintf("%.2f%% [%.2f%%, %.2f%%]", 100 * r, 100 * lo, 100 * hi))
  }
  #' Mean peak queue cell with its half-width
  #'
  #' @param i Pool index.
  #' @param k Row index.
  #' @return The cell text.
  peak <- function(i, k) {
    sprintf("%s \u00b1 %s", res_num(d[[paste0("peak_queue_", i)]][k], 1L),
            res_num(d[[paste0("peak_queue_", i, "_ci")]][k], 1L))
  }
  rows <- lapply(seq_len(nrow(d)), function(k) {
    c(if (d$size[k] == 0) "None" else as.character(d$size[k]),
      res_num(d$mean_events[k], 1L),
      pct(d$dow_event_rate[k], d$dow_event_lower[k], d$dow_event_upper[k]),
      pct(d$dow_ordinary_rate[k], d$dow_ordinary_lower[k], d$dow_ordinary_upper[k]),
      vapply(names(SURGE_SIZE_PEAKS), function(p) peak(SURGE_SIZE_PEAKS[[p]], k), character(1)))
  })
  res_table(c("Event size", "Events/run", "Died of wounds, event casualties",
              "Died of wounds, ordinary casualties", names(SURGE_SIZE_PEAKS)), rows)
}

#' Defaults for one cell of a strategic evacuation table
AIRLIFT_CELL_DEFAULTS <- list(m = 1, dp = 2L, ci = TRUE, unit = "", neg = FALSE)

#' One cell of a strategic evacuation table
#'
#' @param x One row of the airlift summary.
#' @param opt Formatting options, overriding `AIRLIFT_CELL_DEFAULTS`.
#' @return The cell text: the mean, with its interval where `ci` is set.
air_cell <- function(x, opt) {
  opt <- modifyList(AIRLIFT_CELL_DEFAULTS, opt)
  a <- x$mean * opt$m
  lo <- x$ci_lower * opt$m
  hi <- x$ci_upper * opt$m
  if (opt$neg) {
    flipped <- c(-a, -hi, -lo)
    a <- flipped[1]
    lo <- flipped[2]
    hi <- flipped[3]
  }
  if (!opt$ci) return(paste0(res_num(a, opt$dp), opt$unit))
  sprintf("%s%s [%s%s, %s%s]", res_num(a, opt$dp), opt$unit, res_num(lo, opt$dp), opt$unit,
          res_num(hi, opt$dp), opt$unit)
}

#' Strategic evacuation tables
#'
#' @param data_dir The data directory.
#' @param which One of `"baseline"`, `"interval"` or `"reliability"`.
#' @param suffix File suffix selecting the scenario's copy; `"_high_intensity"` reads
#'   the sweeps measured at high intensity, which carry no baseline arm.
#' @return The table lines.
build_airlift <- function(data_dir, which, suffix = "") {
  d <- res_read(paste0("airlift/", res_file("airlift_summary", suffix)), data_dir)
  sweep_scenario <- if (nzchar(suffix)) "high_intensity" else "moderate_intensity"
  #' One airlift summary row
  #'
  #' @param col The column specification.
  #' @param resp The response key.
  #' @return A one-row data frame.
  pick <- function(col, resp) {
    x <- d[d$arm == col[[1]] & d$scenario == col[[2]] & abs(d$value - col[[3]]) < 1e-9 &
             d$response == resp, ]
    stopifnot(nrow(x) == 1L)
    x
  }
  share <- list(m = 100, dp = 0L, unit = "%")
  spec <- switch(which,
    baseline = list(
      header = c("Response at the shipped schedule", "Moderate intensity", "High intensity"),
      cols = list(list("baseline", "moderate_intensity", 0), list("high", "high_intensity", 0)),
      rows = list(
        list("Casualties boarded", "boarded", list()),
        list("Still waiting at the close", "queued_at_end", list()),
        list("Mean wait (days)", "mean_wait_days", list()),
        list("Share of R2E holding beds held by the evacuation wait", "hold_evac_share", share),
        list("Role 4 peak occupancy (concurrent patients)", "role4_peak", list()),
        list("Days the peak falls before the campaign ends", "role4_peak_after_end",
             list(neg = TRUE))
      )
    ),
    interval = list(
      header = c("Response by interval between sorties", "3 days", "5 days", "7 days (shipped)",
                 "10 days", "14 days"),
      cols = lapply(c(3, 5, 7, 10, 14), function(v) list("interval", sweep_scenario, v)),
      rows = list(
        list("Sorties flown", "sorties_flown", list(ci = FALSE)),
        list("Mean wait (days)", "mean_wait_days", list()),
        list("Share of R2E holding beds held by the evacuation wait", "hold_evac_share", share),
        list("Ventilated pre-flight intensive care hold (hours)", "ventilated_hold_hours",
             list())
      )
    ),
    reliability = list(
      header = c("Response by configured cancellation probability", "0%", "5%", "10%", "15%",
                 "25%", "40%"),
      cols = lapply(c(0, 0.05, 0.10, 0.15, 0.25, 0.40), function(v) {
        list("reliability", sweep_scenario, v)
      }),
      rows = list(
        list("Sorties flown", "sorties_flown", list(ci = FALSE)),
        list("Realised cancellation rate", "cancellation_rate", c(share, list(ci = FALSE))),
        list("Mean wait (days)", "mean_wait_days", list()),
        list("Share of R2E holding beds held by the evacuation wait", "hold_evac_share", share)
      )
    )
  )
  rows <- lapply(spec$rows, function(r) {
    c(r[[1]], vapply(spec$cols, function(col) air_cell(pick(col, r[[2]]), r[[3]]), ""))
  })
  res_table(spec$header, rows)
}

#' Queue clearance by resource pool at the two casualty intensities
#'
#' @param data_dir The data directory.
#' @return The table lines.
build_queue_clearance <- function(data_dir) {
  d <- res_read("time_series/queue_clearance.csv", data_dir)
  pools <- c("R2B reception overflow", "R2B holding beds", "R2E operating theatres",
             "R2E post-operative overflow", "R2E holding beds", "R2E staging overflow")
  #' One stage and intensity row of the degraded care table
  #'
  #' @param pool The resource pool.
  #' @param intensity See the enclosing function.
  #' @return The row's cells.
  cell <- function(pool, intensity) {
    x <- d[d$pool == pool & d$intensity == intensity, ]
    q <- quantile(x$longest_busy_days, c(0.25, 0.75))
    c(sprintf("%.0f%%", 100 * median(x$zero_share)),
      sprintf("%.1f (%.1f\u2013%.1f)", median(x$longest_busy_days), q[[1]], q[[2]]))
  }
  rows <- lapply(pools, function(p) {
    m <- cell(p, "Moderate intensity")
    h <- cell(p, "High intensity")
    c(p, m, h)
  })
  res_table(c("Resource pool", "Moderate: queue empty", "Moderate: longest run above zero (days)",
              "High: queue empty", "High: longest run above zero (days)"), rows)
}

#' Degraded post-operative care rate by stage and intensity
#'
#' @param data_dir The data directory.
#' @return The table lines.
build_degraded_care <- function(data_dir) {
  d <- res_read("time_series/degraded_care_series.csv", data_dir)
  last <- max(d$day)
  first <- min(d$day)
  rows <- list()
  for (it in c("Moderate intensity", "High intensity")) {
    for (st in c("Stabilisation", "Post-definitive care")) {
      x <- d[d$intensity == it & d$stage == st, ]
      #' Unweighted rate over a day range
      #'
      #' @param a First bound.
      #' @param b Second bound.
      #' @return The rate.
      w <- function(a, b) {
        y <- x[x$day >= a & x$day <= b & !is.na(x$daily_rate), ]
        sum(y$daily_rate * y$n_decisions) / sum(y$n_decisions)
      }
      m <- tapply(x$daily_rate, x$day, median, na.rm = TRUE)
      hit <- as.integer(names(m))[which(m >= 0.999)[1]]
      cum <- median(x$cumulative_rate[x$day == last], na.rm = TRUE)
      reached <- if (is.na(hit)) "not reached" else as.character(hit)
      #' Format a share as a percentage with one decimal
      #'
      #' @param v A value.
      #' @return The formatted share.
      pct <- function(v) sprintf("%.1f%%", 100 * v)
      rows[[length(rows) + 1L]] <- c(paste(it, st, sep = ": "), reached, pct(w(first, first + 9)),
                                     pct(w(last - 9, last)), pct(cum))
    }
  }
  res_table(c("Intensity and stage", "First day the median daily rate reaches 100%",
              "First ten days", "Last ten days", "Whole campaign"), rows)
}

#' Post-operative intensive care gate comparison table
#'
#' @param data_dir The data directory.
#' @param suffix Scenario suffix of the evidence files, `""` for the shipped configuration.
#' @return The table lines.
build_icu_gate <- function(data_dir, suffix = "") {
  s <- res_read(res_file("icu_gate/icu_gate_summary", suffix), data_dir)
  p <- res_read(res_file("icu_gate/icu_gate_paired", suffix), data_dir)
  spec <- list(c("R2E ICU utilisation (%)", "icu_occupancy", 100, 1L),
               c("Died of wounds per run", "total_dow", 1, 2L),
               c("Total casualties", "total_casualties", 1, 1L))
  rows <- lapply(spec, function(r) {
    a <- s[s$response == r[2] & s$gate_enabled == 0, ]
    b <- s[s$response == r[2] & s$gate_enabled == 1, ]
    d <- p[p$response == r[2], ]
    sc <- as.numeric(r[3])
    dp <- as.integer(r[4])
    c(r[1], res_ci(a$mean, a$ci_lower, a$ci_upper, dp, sc, big = TRUE),
      res_ci(b$mean, b$ci_lower, b$ci_upper, dp, sc, big = TRUE),
      paste0(sprintf("%s [%s, %s]", res_num(d$difference * sc, dp, TRUE, TRUE),
                     res_num(d$ci_lower * sc, dp, TRUE, TRUE),
                     res_num(d$ci_upper * sc, dp, TRUE, TRUE)), res_holm_mark(d)))
  })
  res_table(c("Measure", "Without the rule", "With the rule", "Paired difference"), rows)
}

#' Strategic airlift collapse classification table
#'
#' @param data_dir The data directory.
#' @param suffix Scenario suffix of the evidence file, `""` for the shipped configuration.
#' @return The table lines.
build_airlift_collapse <- function(data_dir, suffix = "") {
  d <- res_read(res_file("airlift/airlift_collapse", suffix), data_dir)
  d <- d[order(d$route, d$probability), ]
  rows <- lapply(seq_len(nrow(d)), function(i) {
    x <- d[i, ]
    c(sprintf("%s, %.0f%%", sub(" airlift$", "", x$route), 100 * x$probability),
      sprintf("%d of %d", x$n_collapsed, x$n_reps),
      sprintf("%.1f%% [%.1f%%, %.1f%%]", 100 * x$rate, 100 * x$ci_lower, 100 * x$ci_upper),
      sprintf("%.2f", x$mean_utilisation), sprintf("%d of %d", x$n_over_capacity, x$n_reps),
      res_num(x$median_backlog, 1L, TRUE), res_num(x$worst_backlog, 1L, TRUE))
  })
  res_table(c("Route and sortie cancellation", "Collapsed", "Collapse rate (exact 95% interval)",
              "Mean utilisation", "Demand at or above places flown",
              "Median closing backlog", "Worst closing backlog"), rows)
}

#' Died-of-wounds rate by post-operative recovery pathway under the rationing rule
#'
#' @param data_dir The data directory.
#' @param suffix Scenario suffix of the evidence file, `""` for the shipped configuration.
#' @return The table lines: casualty-replications, deaths and the pooled rate for
#'   each pathway in the arm where the rule is in force.
#'
#' @details Pooled over replications rather than averaged per replication, most
#'   replications carrying a handful of deaths on each pathway.
build_icu_gate_pathways <- function(data_dir, suffix = "") {
  r <- res_read(res_file("icu_gate/icu_gate_replications", suffix), data_dir)
  on <- r[r$gate_enabled == 1, ]
  #' One pathway row of the table
  #'
  #' @param label The pathway's name.
  #' @param n Pooled casualty-replications on the pathway.
  #' @param d Pooled deaths of wounds on the pathway.
  #' @return The row's four cells.
  one <- function(label, n, d) {
    c(label, res_num(n, 0L, big = TRUE), res_num(d, 0L, big = TRUE),
      paste0(res_num(100 * d / n, 2L), "%"))
  }
  res_table(c("Recovery pathway", "Casualty-replications", "Died of wounds", "Rate"),
            list(one("Intensive care bed", sum(on$icu_pathway_n), sum(on$icu_pathway_dow)),
                 one("Holding bed", sum(on$hold_pathway_n), sum(on$hold_pathway_dow))))
}

#' Paired comparisons and the half-width each was sized against
#'
#' @details One entry per paired difference the resolution table prints: the
#'   evidence file, the response, the arm it is measured from and to, the arm
#'   column, the half-width the experiment sized it against (the
#'   `PAIRED_HALF_WIDTHS` of its script, or the `*_HALF_WIDTHS` of a sweep's
#'   module), and the row label. A high-intensity comparison reads that copy of
#'   the file and says so in its label. An optional eighth element scales the
#'   difference and the half-width for printing, a proportion being shown in
#'   percentage points. A half-width is a target the
#'   script chose in the response's own units, so it is held beside the
#'   difference rather than recomputed from it.
RESOLUTION_ROWS <- list(
  list("hold_window/hold_window_paired.csv", "r2e_first_surgeries", NA, 0, 60, 2,
       "Hold window, R2E first surgeries"),
  list("hold_window/hold_window_paired.csv", "r2e_theatre_deferred", NA, 0, 60, 1,
       "Hold window, R2E theatre entry deferred"),
  list("hold_window/hold_window_paired.csv", "diverted_busy", NA, 0, 60, 2,
       "Hold window, diverted for a busy theatre"),
  list("hold_window/hold_window_paired.csv", "total_dow", NA, 0, 60, 0.5,
       "Hold window, died of wounds"),
  list("icu_gate/icu_gate_paired.csv", "total_dow", NA, 0, 1, 0.5,
       "Intensive care gate, died of wounds"),
  list("policy/policy_sweep_paired.csv", "total_dow", "policy_days", 21, 15, 1,
       "Policy 15 days against 21, died of wounds"),
  list("policy/policy_sweep_paired.csv", "total_dow", "policy_days", 21, 45, 1,
       "Policy 45 days against 21, died of wounds"),
  list("policy/policy_sweep_paired.csv", "total_dow", "policy_days", 21, 60, 1,
       "Policy 60 days against 21, died of wounds"),
  list("policy/saturation_sweep_paired.csv", "total_dow", NA, 0, 2, 1,
       "Saturation release at 2, died of wounds"),
  list("policy/saturation_sweep_paired.csv", "total_rtd", NA, 0, 2, 10,
       "Saturation release at 2, returns to duty"),
  list("policy/saturation_sweep_paired.csv", "theatre_mean_queue", "arm", 0, 2, 1,
       "Saturation release at 2, R2E theatre queue"),
  list("icu_gate/icu_gate_paired.csv", "icu_occupancy", "arm", 0, 1, 0.02,
       "Intensive care gate, intensive care utilisation (percentage points)", 100),
  list("icu_gate/icu_gate_paired_high_intensity.csv", "total_dow", "arm", 0, 1, 0.5,
       "Intensive care gate, died of wounds, high intensity"),
  list("surgical_teams/surgical_team_sweep_paired.csv",
       "total_dow", "arm", "R2E 3, R2B 1", "R2E 3, R2B 2", 1,
       "Second R2B section, died of wounds"),
  list("r2b_theatre/r2b_theatre_sweep_paired.csv", "total_dow", "arm",
       "R2B 2 sections, 1 theatre", "R2B 2 sections, 2 theatres", 1,
       "Second R2B theatre at two sections, died of wounds"),
  list("surgical_teams/surgical_team_sweep_paired.csv",
       "total_dow", "arm", "R2E 3, R2B 1", "R2E 4, R2B 1", 1,
       "Fourth R2E section, died of wounds"),
  list("surgical_package/surgical_package_paired_high_intensity.csv",
       "total_dow", "arm", "R2B package", "R2B package, R2E 4 sections", 1,
       "Fourth R2E section with the R2B package, died of wounds, high intensity"),
  list("surgical_package/surgical_package_paired_high_intensity.csv",
       "total_dow", "arm", "R2B package, R2E 6 sections, 3 theatres",
       "R2B package, R2E 6 sections, 3 theatres, 12 ICU", 1,
       "Twelve intensive care beds in the full package, died of wounds, high intensity"),
  list("ot_beds/ot_bed_sweep_paired.csv",
       "theatre_mean_queue", "arm", "2 theatres, 3 sections", "3 theatres, 3 sections", 1,
       "Third theatre at three sections, R2E theatre queue"),
  list("ot_beds/ot_bed_sweep_paired.csv",
       "total_dow", "arm", "2 theatres, 3 sections", "3 theatres, 3 sections", 1,
       "Third theatre at three sections, died of wounds"),
  list("ot_beds/ot_bed_sweep_paired.csv",
       "total_dow", "arm", "2 theatres, 6 sections", "3 theatres, 6 sections", 1,
       "Third theatre at six sections, died of wounds"),
  list("ot_beds/ot_bed_sweep_paired_high_intensity.csv",
       "theatre_mean_queue", "arm", "2 theatres, 3 sections", "3 theatres, 3 sections", 1,
       "Third theatre at three sections, R2E theatre queue, high intensity"),
  list("ot_beds/ot_bed_sweep_paired_high_intensity.csv",
       "total_dow", "arm", "2 theatres, 3 sections", "3 theatres, 3 sections", 1,
       "Third theatre at three sections, died of wounds, high intensity"),
  list("icu_beds/icu_bed_sweep_paired.csv", "total_dow", "arm", "4 beds", "12 beds", 1,
       "Twelve intensive care beds, died of wounds"),
  list("icu_beds/icu_bed_sweep_paired.csv", "total_rtd", "arm", "4 beds", "12 beds", 10,
       "Twelve intensive care beds, returns to duty"),
  list("icu_beds/icu_bed_sweep_paired_high_intensity.csv",
       "total_dow", "arm", "4 beds", "6 beds", 1,
       "Six intensive care beds, died of wounds, high intensity"),
  list("icu_beds/icu_bed_sweep_paired_high_intensity.csv",
       "total_dow", "arm", "4 beds", "16 beds", 1,
       "Sixteen intensive care beds, died of wounds, high intensity"),
  list("triage_split/triage_sweep_paired.csv", "total_dow", "arm", "P1 65%", "P1 30%", 1,
       "Priority 1 share of 30%, died of wounds"),
  list("post_definitive/post_definitive_sweep_paired.csv",
       "total_dow", "arm", "ICU share 100%", "ICU share 25%", 1,
       "Post-definitive share of a quarter, died of wounds"),
  list("post_definitive/post_definitive_sweep_paired_high_intensity.csv",
       "total_dow", "arm", "ICU share 100%", "ICU share 25%", 1,
       "Post-definitive share of a quarter, died of wounds, high intensity"),
  list("airlift_places/airlift_places_paired.csv",
       "total_dow", "arm", "36/54, 7 days", "45/45, 3 days", 1,
       "45 critical places every three days, died of wounds"),
  list("evac_delay/evac_delay_sweep_paired_high_intensity.csv",
       "total_dow", "arm", "No delay", "6 hours", 1,
       "Six-hour evacuation delay, died of wounds, high intensity"),
  list("evac_delay/evac_delay_sweep_paired_high_intensity.csv",
       "total_dow", "arm", "No delay", "1 day", 1,
       "One-day evacuation delay, died of wounds, high intensity"),
  list("evac_delay/evac_delay_sweep_paired_high_intensity.csv",
       "theatre_mean_queue", "arm", "No delay", "30 days", 1,
       "Thirty-day evacuation delay, R2E theatre queue, high intensity")
)

#' Every paired comparison the resolution tables draw on, read from its evidence
#'
#' @param data_dir The data directory.
#' @return One list per entry of `RESOLUTION_ROWS`, holding the entry (`spec`) and its
#'   single paired-difference row (`hit`).
res_resolution_hits <- function(data_dir) {
  lapply(RESOLUTION_ROWS, function(r) {
    p <- res_read(r[[1]], data_dir)
    hit <- p[p$response == r[[2]] & p$from == r[[4]] & p$to == r[[5]], ]
    if (nrow(hit) != 1L) {
      stop(sprintf("expected one '%s' paired row from %s to %s in %s, found %d", r[[2]], r[[4]],
                   r[[5]], r[[1]], nrow(hit)), call. = FALSE)
    }
    list(spec = r, hit = hit)
  })
}

#' Family-wise level at which a paired difference counts as resolved
#'
#' @details The Holm adjustment is applied within each paired-difference file,
#'   one experiment at one intensity (holm_adjust(), R/analysis_common.R); a
#'   difference is resolved when its interval excludes zero and its adjusted
#'   p-value is at most this level. Restated here rather than read from that
#'   module, `R/results.R` being base R alone.
RES_HOLM_ALPHA <- 0.05

#' Whether a paired difference's interval contains zero
#'
#' @param hit One paired-difference row.
#' @return TRUE where the 95% interval spans zero.
res_spans_zero <- function(hit) {
  hit$ci_lower <= 0 && hit$ci_upper >= 0
}

#' Whether a paired difference is resolved
#'
#' @param hit One paired-difference row, carrying `p_holm`.
#' @return TRUE where the interval excludes zero and the Holm-adjusted p-value is
#'   at most RES_HOLM_ALPHA; an error where the file carries no adjusted p-value,
#'   so a file written before the adjustment cannot pass as resolved.
res_resolved <- function(hit) {
  if (!"p_holm" %in% names(hit)) {
    stop("paired-difference file carries no p_holm column", call. = FALSE)
  }
  !res_spans_zero(hit) && !is.na(hit$p_holm) && hit$p_holm <= RES_HOLM_ALPHA
}

#' Marker a paired difference carries where it excludes zero but fails the Holm adjustment
#'
#' @details A dagger, written as an escape so the source stays ASCII. A table
#'   cell carrying it reports an interval that excludes zero for a difference the
#'   experiment's family of comparisons does not resolve (res_resolved()), so a
#'   reader of the cell, and of any sentence quoting it, sees the distinction.
RES_HOLM_MARK <- "\u2020"

#' The Holm marker for one paired difference, or nothing
#'
#' @param hit One paired-difference row, carrying `p_holm`.
#' @return RES_HOLM_MARK where the interval excludes zero and the difference is
#'   not resolved, otherwise the empty string.
res_holm_mark <- function(hit) {
  if (!res_spans_zero(hit) && !res_resolved(hit)) RES_HOLM_MARK else ""
}

#' A Holm-adjusted p-value as one cell
#'
#' @param p The adjusted p-value.
#' @return Three decimal places, or "<0.001".
res_p_cell <- function(p) {
  if (is.na(p)) return("not tested")
  if (p < 0.001) "<0.001" else sprintf("%.3f", p)
}

#' A paired difference and its interval as one cell
#'
#' @param hit One paired-difference row.
#' @param scale Factor the difference and its bounds are multiplied by for printing.
#' @return The cell text, signed to two decimal places.
res_paired_cell <- function(hit, scale = 1) {
  sprintf("%s [%s, %s]", res_num(scale * hit$difference, 2L, plus = TRUE),
          res_num(scale * hit$ci_lower, 2L, plus = TRUE),
          res_num(scale * hit$ci_upper, 2L, plus = TRUE))
}

#' Print scale of one resolution row
#'
#' @param spec One entry of `RESOLUTION_ROWS`.
#' @return Its eighth element where it has one, otherwise 1.
res_row_scale <- function(spec) {
  if (length(spec) >= 8L) spec[[8]] else 1
}

#' Resolution of the paired differences the experiments leave open
#'
#' @param data_dir The data directory.
#' @return The table lines: each difference not resolved, with its Holm-adjusted
#'   p-value, the half-width its experiment sized it against and the replications
#'   that half-width requires.
#'
#' @details A comparison is resolved where its interval excludes zero and it
#'   survives the Holm adjustment within its experiment (res_resolved()), and is then
#'   left out here and printed by `build_resolved()` instead. The split is taken from
#'   the evidence on every render, so a re-run that resolves a difference moves it
#'   between the tables rather than leaving it listed as open.
build_resolution <- function(data_dir) {
  hits <- Filter(function(h) !res_resolved(h$hit), res_resolution_hits(data_dir))
  rows <- lapply(hits, function(h) {
    k <- res_row_scale(h$spec)
    c(h$spec[[7]], res_paired_cell(h$hit, k), res_p_cell(h$hit$p_holm),
      res_num(k * h$spec[[6]], 1L), res_num(h$hit$reps_needed, 0L, big = TRUE))
  })
  res_table(c("Comparison", "Paired difference", "Holm-adjusted p", "Half-width sought",
              "Replications needed"), rows)
}

#' The paired differences the experiments resolved
#'
#' @param data_dir The data directory.
#' @return The table lines: each comparison of `RESOLUTION_ROWS` that is resolved,
#'   with its difference, interval and Holm-adjusted p-value.
build_resolved <- function(data_dir) {
  hits <- Filter(function(h) res_resolved(h$hit), res_resolution_hits(data_dir))
  rows <- lapply(hits, function(h) {
    k <- res_row_scale(h$spec)
    c(h$spec[[7]], res_paired_cell(h$hit, k), res_p_cell(h$hit$p_holm))
  })
  res_table(c("Comparison", "Paired difference", "Holm-adjusted p"), rows)
}

#' Rows of a printed resolution table that are resolved
#'
#' @param text A document as one string.
#' @param span The name of the generated span holding the table.
#' @return The comparison labels of every row whose printed interval excludes zero
#'   and whose printed Holm-adjusted p-value is at most RES_HOLM_ALPHA; empty where
#'   no row is resolved. An error where the span is absent.
#'
#' @details Reads the interval and the adjusted p-value as the document prints
#'   them rather than from the evidence, so a row typed or rendered into the table
#'   is caught whatever produced it.
res_resolution_resolved_rows <- function(text, span = "resolution") {
  open <- sprintf("<!-- GEN %s -->", span)
  at <- regexpr(open, text, fixed = TRUE)
  if (at < 0L) stop(sprintf("no '%s' span in the document", span), call. = FALSE)
  body <- substr(text, at + nchar(open), nchar(text))
  body <- substr(body, 1L, regexpr("<!-- /GEN -->", body, fixed = TRUE) - 1L)
  lines <- strsplit(trimws(body), "\n")[[1]]
  rows <- lapply(lines[-(1:2)], res_cells)
  #' Parse one printed bound
  #'
  #' @param x The bound as printed, signed with a plus or a minus sign.
  #' @return The bound as a numeric.
  bound <- function(x) as.numeric(gsub(",", "", gsub("\u2212", "-", sub("^\\+", "", x))))
  #' Parse one printed adjusted p-value
  #'
  #' @param x The p-value as printed, a decimal or "<0.001".
  #' @return The p-value as a numeric, NA where it is not printed as one.
  p_of <- function(x) if (identical(x, "<0.001")) 0 else suppressWarnings(as.numeric(x))
  out <- character(0)
  for (r in rows) {
    ci <- regmatches(r[2], regexec("\\[([^]]+), ([^]]+)\\]", r[2]))[[1]]
    excludes <- length(ci) != 3L || bound(ci[2]) > 0 || bound(ci[3]) < 0
    p <- if (length(r) >= 3L) p_of(r[3]) else NA_real_
    if (excludes && !is.na(p) && p <= RES_HOLM_ALPHA) out <- c(out, r[1])
  }
  out
}

#' Value of a step function at given times
#'
#' @param t_ev Times at which the function changes, increasing.
#' @param v_ev Value the function takes from each of those times.
#' @param at Times to evaluate at.
#' @return The function's value at each of `at`, taking the first value before the
#'   first change.
res_step_at <- function(t_ev, v_ev, at) {
  v_ev[pmax(findInterval(at, t_ev), 1L)]
}

#' Time-weighted statistics of one resource over a campaign
#'
#' @param resources The resource monitor, with `resource`, `time`, `server`,
#'   `queue` and `capacity` columns.
#' @param name The resource's name.
#' @param window_min The campaign length in minutes.
#' @return A list of `util` (servers in use over capacity, both time-weighted,
#'   so a resource open half the campaign is measured over that half), `open`
#'   (the share of the campaign with capacity above zero), `queue_share` (the
#'   share of the campaign with a queue of one or more) and `mean_in_use`.
res_resource_stats <- function(resources, name, window_min) {
  x <- resources[resources$resource == name & resources$time <= window_min, ]
  x <- x[order(x$time), ]
  dt <- pmax(c(x$time[-1], window_min) - x$time, 0)
  list(util = sum(x$server * dt) / max(sum(x$capacity * dt), 1e-9),
       open = sum(dt * (x$capacity > 0)) / window_min,
       queue_share = sum(dt * (x$queue >= 1)) / window_min,
       mean_in_use = sum(x$server * dt) / window_min)
}

#' Share of a surgical section's open time with casualties waiting for a section
#'
#' @param resources The resource monitor.
#' @param section The R2E surgical section number.
#' @param window_min The campaign length in minutes.
#' @return The share of the time the section was rostered open during which
#'   one or more casualties waited for the first surgical section free.
#'
#' @details A casualty waits on its team's section pool rather than on any one
#'   section (seize_first_free_section(), R/trajectories_common.R), so the queue
#'   is the R2E section pools' and the section's own roster sets the time it is
#'   measured over.
res_section_queue_share <- function(resources, section, window_min) {
  r <- resources[resources$time <= window_min, ]
  pools <- r[grepl("^pool_r2eheavy_surg_[0-9]+$", r$resource), ]
  pools <- pools[order(pools$resource, pools$time), ]
  pools$dq <- ave(pools$queue, pools$resource, FUN = function(q) q - c(0, head(q, -1)))
  ev <- aggregate(dq ~ time, pools, sum)
  ev <- ev[order(ev$time), ]
  ev$q <- cumsum(ev$dq)
  anchor <- r[grepl(sprintf("^c_r2eheavy_surg_%d_surgeon_1_", section), r$resource), ]
  anchor <- anchor[order(anchor$time), ]
  tt <- sort(unique(c(ev$time, anchor$time, 0)))
  dur <- diff(c(tt, window_min))
  queued <- res_step_at(ev$time, ev$q, tt) >= 1
  open <- res_step_at(anchor$time, anchor$capacity, tt) > 0
  sum(dur * (queued & open)) / sum(dur * open)
}

#' Places and boardings of every flown sortie on one airlift seat pool
#'
#' @param res The run's resource monitor.
#' @param pool The seat pool's resource name, "ame" or "ame_critical".
#' @return A data frame of `time`, `added` (places the sortie opened) and
#'   `boarded` (casualties boarded on it), one row per sortie that opened the
#'   pool.
#'
#' @details A sortie opens the pool, serves its queue and closes it in one
#'   instant, so its rows share a timestamp: the places are the peak capacity at
#'   that time less the capacity before it, and the boardings the server count
#'   after it less the count before it. The base R reading of
#'   `compute_ame_sorties()` (R/analysis_role4_ame.R), which needs dplyr.
ame_pool_sorties <- function(res, pool) {
  r <- res[res$resource == pool, ]
  r <- r[order(r$time, seq_len(nrow(r))), ]
  out <- lapply(unique(r$time), function(t) {
    prior <- r[r$time < t, ]
    cap0 <- if (nrow(prior) > 0) prior$capacity[nrow(prior)] else 0
    srv0 <- if (nrow(prior) > 0) prior$server[nrow(prior)] else 0
    at_t <- r[r$time == t, ]
    added <- max(at_t$capacity) - cap0
    if (added <= 0) return(NULL)
    data.frame(time = t, added = added, boarded = at_t$server[nrow(at_t)] - srv0)
  })
  do.call(rbind, c(list(data.frame(time = numeric(0), added = numeric(0),
                                   boarded = numeric(0))), out))
}

#' Strategic evacuation measurements of one seed-42 campaign
#'
#' @param wide Function returning the last value of one attribute for every
#'   casualty, as `seed42_verification_rows()` builds it.
#' @param res The run's resource monitor.
#' @param cfg The parsed configuration the run used.
#' @param days The campaign length in days.
#' @return A data frame of `metric`, `value` and `configured`.
#'
#' @details A sortie scheduled at the horizon itself never resolves, the run
#'   ending at that instant, so the expected count of sorties flown takes the
#'   scheduled sorties strictly before it, none when the interval is zero or
#'   longer than the campaign.
seed42_evacuation_rows <- function(wide, res, cfg, days) {
  dec <- wide("evacuation_decision_day")
  boarded <- sum(!is.na(wide("ame_departure_time")))
  wait <- wide("ame_wait_minutes")
  interval <- cfg$vars$role4$ame$schedule_interval_days
  scheduled <- if (interval > 0 && interval <= days) {
    sum(seq(interval, days, by = interval) < days)
  } else {
    0
  }
  std <- ame_pool_sorties(res, "ame")
  crit <- ame_pool_sorties(res, "ame_critical")
  data.frame(
    metric = c("decisions", "boarded", "still_waiting_at_close", "mean_wait_days",
               "p90_wait_days", "sorties_flown", "places_empty_critical",
               "places_empty_standard"),
    value = c(sum(!is.na(dec)), boarded, sum(!is.na(dec)) - boarded,
              mean(wait, na.rm = TRUE) / DAY_MIN,
              unname(quantile(wait, 0.9, na.rm = TRUE)) / DAY_MIN, nrow(std),
              mean(crit$added - crit$boarded), mean(std$added - std$boarded)),
    configured = c(rep(NA_real_, 5),
                   scheduled * (1 - cfg$vars$role4$ame$failure_probability),
                   NA_real_, NA_real_),
    stringsAsFactors = FALSE
  )
}

#' Mean census of the overflow resources matching one pattern over a campaign
#'
#' @param res The run's resource monitor.
#' @param pattern Regular expression matching the overflow resources.
#' @param horizon End of the campaign, in minutes.
#' @return The time-weighted mean number of casualties in them, zero where none
#'   was used.
#'
#' @details Each resource's server count is a step function between its rows,
#'   integrated to the horizon; the base R form of overflow_window_census()
#'   (R/queue_series.R).
overflow_mean_census <- function(res, pattern, horizon) {
  r <- res[grepl(pattern, res$resource) & res$time <= horizon, ]
  area <- 0
  for (name in unique(r$resource)) {
    x <- r[r$resource == name, ]
    x <- x[order(x$time, seq_len(nrow(x))), ]
    area <- area + sum(x$server * diff(c(x$time, horizon)))
  }
  area / horizon
}

#' Placement and overflow measurements of one seed-42 campaign
#'
#' @param wide Function returning the last value of one attribute for every
#'   casualty, as `seed42_verification_rows()` builds it.
#' @param res The run's resource monitor.
#' @param days The campaign length in days.
#' @return A data frame of `metric` and `value`: the casualties placed at each
#'   point of care by where they were placed, then the mean overflow census of
#'   each point.
seed42_placement_rows <- function(wide, res, days) {
  #' Casualties whose attribute takes one value
  #'
  #' @param key Attribute key.
  #' @param val Value counted.
  #' @return The count.
  n_at <- function(key, val) sum(wide(key) == val, na.rm = TRUE)
  stays <- wide("post_op_pathway")[names(wide("r2e_post_op_start"))]
  counts <- c(
    reception_resuscitation = n_at("r2b_reception_bed", 1),
    reception_holding = n_at("r2b_reception_bed", 2),
    reception_overflow = n_at("r2b_reception_bed", 3),
    evac_wait_icu = n_at("r2b_evac_wait_bed", 1),
    evac_wait_holding = n_at("r2b_evac_wait_bed", 2),
    evac_wait_overflow = n_at("r2b_evac_wait_bed", 3),
    stabilisation_icu = sum(stays == 1, na.rm = TRUE),
    stabilisation_holding = sum(stays == 2, na.rm = TRUE),
    stabilisation_overflow = sum(stays == 3, na.rm = TRUE),
    post_definitive_icu = n_at("post_definitive_pathway", 1),
    post_definitive_holding = n_at("post_definitive_pathway", 2),
    post_definitive_overflow = n_at("post_definitive_pathway", 3),
    staging_holding = n_at("r2e_stage_bed", 2),
    staging_overflow = n_at("r2e_stage_bed", 3)
  )
  horizon <- days * DAY_MIN
  census <- c(
    census_reception = overflow_mean_census(res, "^overflow_r2b_reception_", horizon),
    census_evac_wait = overflow_mean_census(res, "^overflow_r2b_evac_wait_", horizon),
    census_post_op = overflow_mean_census(res, "^overflow_r2e_post_op_", horizon),
    census_pre_flight = overflow_mean_census(res, "^overflow_r2e_pre_flight_", horizon),
    census_staging = overflow_mean_census(res, "^overflow_r2e_staging_", horizon)
  )
  data.frame(metric = c(names(counts), names(census)),
             value = c(unname(counts), unname(census)), stringsAsFactors = FALSE)
}

#' Verification measurements of one seed-42 campaign
#'
#' @param mon The monitoring list of one run, with `arrivals` and `attributes`.
#' @param cfg The parsed configuration the run used.
#' @param days The campaign length in days.
#' @return A data frame of `section`, `metric`, `value` and `configured`, the
#'   last the configured expectation the realised value is read against or `NA`.
#'   A generator's configured daily mean is per thousand personnel, so a stream's
#'   expectation is that mean times its population over a thousand times the
#'   days; the force regeneration cycle moves the population a little over the
#'   campaign, which the comparison therefore carries as a small drift.
#'
#' @details Only what verifies a mechanism that replication cannot show: that
#'   each arrival stream realises its configured rate, that the triage and
#'   damage control splits realise their configured shares, that the strategic
#'   evacuation timeline closes, and the force regeneration trace. A run's
#'   performance is measured by the replicated experiments, not by this.
seed42_verification_rows <- function(mon, cfg, days) {
  att <- mon$attributes[order(mon$attributes$time), ]
  last <- att[!duplicated(paste(att$name, att$key), fromLast = TRUE), ]
  #' Last value of one attribute for every casualty
  #'
  #' @param key The attribute key.
  #' @return A named numeric vector.
  wide <- function(key) {
    x <- last[last$key == key, ]
    setNames(x$value, x$name)
  }
  # Read with ongoing = TRUE, the monitor lists a casualty still mid-activity at
  # the horizon twice, so each name is counted once, as the arrival diagnostics do.
  arr_names <- unique(mon$arrivals$name)
  acc <- new.env()
  acc$rows <- list()
  #' Append one measurement to the verification table
  #'
  #' @param section The section name.
  #' @param metric The response key.
  #' @param value The measured value.
  #' @param configured The configured expectation.
  #' @return Invisibly NULL.
  add <- function(section, metric, value, configured = NA_real_) {
    row <- data.frame(section = section, metric = metric, value = value,
                      configured = configured, stringsAsFactors = FALSE)
    acc$rows[[length(acc$rows) + 1L]] <- row
  }
  streams <- c("wia_cbt", "wia_spt", "kia_cbt", "kia_spt", "dnbi_cbt", "dnbi_spt")
  for (st in streams) {
    n <- sum(grepl(paste0("^", st, "[0-9]+$"), arr_names))
    pop <- if (grepl("_cbt$", st)) cfg$pops$combat else cfg$pops$support
    expected <- cfg$vars$generators[[st]]$mean_daily * pop / 1000 * days
    add("generation", paste0(st, "_total"), n, expected)
  }
  add("generation", "arrivals_total", length(arr_names))
  pri <- wide("priority")
  pri <- pri[!is.na(pri)]
  dtype <- wide("dnbi_type")[names(pri)]
  # The trauma split applies to wounded and non-battle injury casualties alone;
  # disease and battle fatigue follow their own rule.
  trauma <- is.na(dtype) | dtype == 3
  share <- c(cfg$vars$r1$priority$one, cfg$vars$r1$priority$two, cfg$vars$r1$priority$three)
  for (k in 1:3) {
    add("triage", paste0("priority_", k), sum(pri[trauma] == k), share[k] * sum(trauma))
  }
  disease <- pri[!is.na(dtype) & dtype == 2]
  add("triage", "disease_priority_1", sum(disease == 1),
      cfg$vars$r1$other$disease_p1_pct * length(disease))
  add("triage", "disease_priority_2", sum(disease == 2),
      cfg$vars$r1$other$disease_surgery_pct * sum(disease != 1))
  add("triage", "disease_priority_3", sum(disease == 3))
  bf <- pri[!is.na(dtype) & dtype == 1]
  add("triage", "battle_fatigue_priority_3", sum(bf == 3), length(bf))
  add("triage", "killed_in_action", sum(grepl("^kia_", arr_names)))
  surg <- unique(c(names(wide("r2b_surgery")[wide("r2b_surgery") == 1]),
                   names(wide("r2e_surgery")[wide("r2e_surgery") == 1])))
  dcs <- wide("dcs_pathway")
  for (k in 1:2) {
    ids <- surg[pri[surg] == k & !is.na(pri[surg])]
    add("damage_control", paste0("priority_", k, "_operated"), length(ids))
    rate <- cfg$vars$r1$other[[paste0("pri", k, "_dcs_rate")]]
    add("damage_control", paste0("priority_", k, "_damage_control"),
        sum(dcs[ids] == 1, na.rm = TRUE), rate * length(ids))
  }
  # Minor casualties, Priority 3 trauma and disease below Priority 1, share one
  # convalescence factor, so the share of them drawing beyond the policy is
  # the triangular base distribution's exceedance of the policy over it.
  reason <- wide("evacuation_reason")
  minor <- names(pri)[(!is.na(pri) & pri == 3 & trauma) |
                        (!is.na(dtype) & dtype == 2 & !is.na(pri) & pri != 1)]
  minor <- intersect(minor, names(reason))
  # As doubles: the product of two spans in minutes overflows an integer.
  base <- lapply(cfg$vars$r2eheavy$holding, as.numeric)
  cut <- cfg$vars$r2eheavy$recovery$evacuation_policy_days * DAY_MIN /
    cfg$vars$r2eheavy$recovery_to_duty$p3_dnbi
  exceed <- if (cut <= base$mode) {
    1 - (cut - base$min)^2 / ((base$max - base$min) * (base$mode - base$min))
  } else {
    max(0, base$max - cut)^2 / ((base$max - base$min) * (base$max - base$mode))
  }
  add("admission", "minor_strategic_evacuation_share",
      100 * mean(reason[minor] != 0), 100 * exceed)
  queued <- wide("rtd_while_queued")
  add("admission", "returned_to_duty_while_queued", sum(queued == 1, na.rm = TRUE))
  add("admission", "battle_fatigue_returned", sum(!is.na(wide("return_day")[names(bf)])))
  placed <- seed42_placement_rows(wide, mon$resources, days)
  for (i in seq_len(nrow(placed))) add("placement", placed$metric[i], placed$value[i])
  evac <- seed42_evacuation_rows(wide, mon$resources, cfg, days)
  for (i in seq_len(nrow(evac))) {
    add("evacuation", evac$metric[i], evac$value[i], evac$configured[i])
  }
  res <- mon$resources
  window <- days * DAY_MIN
  bypass <- wide("r2b_bypass_reason")
  add("surgical_load", "r2b_diverted_team_off_shift", sum(bypass == 1, na.rm = TRUE))
  add("surgical_load", "r2b_diverted_theatre_busy", sum(bypass == 2, na.rm = TRUE))
  hold_beds <- unique(res$resource[grepl("^b_r2b_hold_", res$resource)])
  add("surgical_load", "r2b_hold_mean_beds_in_use",
      sum(vapply(hold_beds, function(n) res_resource_stats(res, n, window)$mean_in_use, 0)))
  for (k in 1:3) {
    anchor <- sprintf("c_r2eheavy_surg_%d_surgeon_1_t1", k)
    st <- res_resource_stats(res, anchor, window)
    add("surgical_load", sprintf("r2e_section_%d_utilisation_of_open_time", k), 100 * st$util)
    add("surgical_load", sprintf("r2e_section_%d_queued_share_of_open_time", k),
        100 * res_section_queue_share(res, k, window))
  }
  force <- att[att$key %in% c("effective_force_combat", "effective_force_support"), ]
  for (key in c("effective_force_combat", "effective_force_support")) {
    f <- force[force$key == key, ]
    for (d in c(0, 90, 180, 270, days)) {
      add("force", paste0(key, "_day_", d), f$value[max(which(f$time <= d * DAY_MIN))])
    }
  }
  do.call(rbind, acc$rows)
}

#' Treated-cohort died-of-wounds rate at 360 days and at each anchor's horizon
#'
#' @param data_dir The data directory.
#' @return The table lines: one row per configuration, the rate and
#'   post-operative share measured at 360 days, then the historical anchor and
#'   the rate and share measured at the anchor's own horizon.
#'
#' @details Two tracked measurements, both written by
#'   tests/checks/check_dow_calibration.R: `dow_calibration.csv` at 360 days,
#'   the horizon every other experiment runs to, which leads the table as the
#'   projection the section reports, and `dow_calibration_anchor.csv` at the
#'   length of the campaign each anchor describes (30 days for Ajax Bay, 82 for
#'   Okinawa), the horizon at which the anchor is asserted. Each column names
#'   its horizon so that a sustained-horizon rate is never read against an
#'   anchor defined at another. The anchor cell says what the anchor is to the
#'   configuration: a target it was fitted to, whose agreement shows the fit
#'   was achieved rather than measuring an outcome, or an independent bound it
#'   was not fitted to. The `moderate_intensity` alias is omitted, being the
#'   shipped default under another name; the calibration check still measures
#'   it to confirm that.
build_dow_calibration <- function(data_dir) {
  at_anchor <- res_read("calibration/dow_calibration_anchor.csv", data_dir)
  sustained <- res_read("calibration/dow_calibration.csv", data_dir)
  labels <- c(default = "Shipped default", high_intensity = "High intensity")
  at_anchor <- at_anchor[at_anchor$scenario %in% names(labels), ]
  #' One measurement's rate and interval as a cell
  #'
  #' @param x One row of a calibration file.
  #' @return The cell text.
  rate_cell <- function(x) {
    sprintf("%.3f%% [%.3f%%, %.3f%%]", 100 * x$rate, 100 * x$ci_lower, 100 * x$ci_upper)
  }
  rows <- lapply(seq_len(nrow(at_anchor)), function(i) {
    a <- at_anchor[i, ]
    l <- sustained[sustained$scenario == a$scenario, ]
    if (nrow(l) != 1L) {
      stop(sprintf("expected one 360-day calibration row for '%s', found %d", a$scenario,
                   nrow(l)), call. = FALSE)
    }
    role <- if (a$kind == "bound") "independent bound, at or below" else "fitted to"
    c(labels[[a$scenario]],
      rate_cell(l), sprintf("%.0f%%", 100 * l$hazard_share), as.character(l$replications),
      sprintf("%s %.2f%% (%s, %d days)", role, 100 * a$target, a$anchor,
              as.integer(a$anchor_days)),
      rate_cell(a), sprintf("%.0f%%", 100 * a$hazard_share), as.character(a$replications))
  })
  res_table(c("Configuration", "Rate at 360 days", "Post-operative share at 360 days",
              "Replications at 360 days", "Historical anchor", "Rate at the anchor's horizon",
              "Post-operative share at the anchor's horizon",
              "Replications at the anchor's horizon"), rows)
}

#' One section of the seed-42 verification measurements as a table
#'
#' @param data_dir The data directory.
#' @param section The section name in `seed42/seed42_verification.csv`.
#' @param labels Named character vector mapping each metric to its row label.
#' @param dp Decimal places for the realised and configured columns, one value for
#'   the table or a vector named by metric.
#' @return The table lines.
build_annex <- function(data_dir, section, labels, dp = 0L) {
  d <- res_read(file.path("seed42", "seed42_verification.csv"), data_dir)
  d <- d[d$section == section, ]
  rows <- lapply(names(labels), function(m) {
    x <- d[d$metric == m, ]
    if (nrow(x) != 1L) {
      stop(sprintf("expected one '%s' metric, found %d", m, nrow(x)), call. = FALSE)
    }
    k <- if (length(dp) > 1L) dp[[m]] else dp
    c(labels[[m]], res_num(x$value, k, TRUE),
      if (is.na(x$configured)) "not applicable" else res_num(x$configured, k, TRUE))
  })
  res_table(c("Measure", "Realised", "Configured expectation"), rows)
}

#' Row labels of the seed-42 casualty generation table, by metric
ANNEX_GENERATION <- c(
  wia_cbt_total = "Combat wounded in action",
  wia_spt_total = "Support wounded in action",
  kia_cbt_total = "Combat killed in action",
  kia_spt_total = "Support killed in action",
  dnbi_cbt_total = "Combat disease and non-battle injury",
  dnbi_spt_total = "Support disease and non-battle injury"
)

#' Row labels of the seed-42 triage table, by metric
ANNEX_TRIAGE <- c(
  priority_1 = "Priority 1, wounded and non-battle injury",
  priority_2 = "Priority 2, wounded and non-battle injury",
  priority_3 = "Priority 3, wounded and non-battle injury",
  disease_priority_1 = "Priority 1, disease (medical emergency)",
  disease_priority_2 = "Priority 2, disease (emergency surgery)",
  disease_priority_3 = "Priority 3, disease",
  battle_fatigue_priority_3 = "Priority 3, battle fatigue",
  killed_in_action = "Killed in action"
)

#' Row labels of the seed-42 Role 2 admission table, by metric
ANNEX_ADMISSION <- c(
  minor_strategic_evacuation_share =
    "Minor casualties evacuated strategically (% of those with a disposition)",
  returned_to_duty_while_queued = "Returned to duty while queued for a holding bed",
  battle_fatigue_returned = "Battle fatigue returned to duty from Role 2"
)

#' Decimal places of the Role 2 admission table, by metric
ANNEX_ADMISSION_DP <- c(
  minor_strategic_evacuation_share = 1L, returned_to_duty_while_queued = 0L,
  battle_fatigue_returned = 0L
)

#' Row labels of the seed-42 placement table, by metric
ANNEX_PLACEMENT <- c(
  reception_resuscitation = "R2B reception, straight to a resuscitation bed",
  reception_holding = "R2B reception, waiting in a holding bed",
  reception_overflow = "R2B reception, waiting in overflow",
  evac_wait_icu = "R2B wait for the evacuation vehicle in intensive care",
  evac_wait_holding = "R2B wait for the evacuation vehicle in a holding bed",
  evac_wait_overflow = "R2B wait for the evacuation vehicle in overflow",
  stabilisation_icu = "R2E stabilisation in intensive care",
  stabilisation_holding = "R2E stabilisation in a holding bed",
  stabilisation_overflow = "R2E stabilisation in overflow",
  post_definitive_icu = "R2E post-definitive care in intensive care",
  post_definitive_holding = "R2E post-definitive care in a holding bed",
  post_definitive_overflow = "R2E post-definitive care in overflow",
  staging_holding = "Evacuees staged in a holding bed",
  staging_overflow = "Evacuees staged in overflow",
  census_reception = "Mean overflow census, R2B reception",
  census_evac_wait = "Mean overflow census, R2B wait for the evacuation vehicle",
  census_post_op = "Mean overflow census, R2E post-operative stays",
  census_pre_flight = "Mean overflow census, R2E pre-flight care",
  census_staging = "Mean overflow census, R2E staging"
)

#' Decimal places of the seed-42 placement table, by metric
ANNEX_PLACEMENT_DP <- setNames(ifelse(startsWith(names(ANNEX_PLACEMENT), "census_"), 2L, 0L),
                               names(ANNEX_PLACEMENT))

#' Row labels of the seed-42 damage control table, by metric
ANNEX_DAMAGE_CONTROL <- c(
  priority_1_operated = "Priority 1 operated",
  priority_1_damage_control = "Priority 1 damage control",
  priority_2_operated = "Priority 2 operated",
  priority_2_damage_control = "Priority 2 damage control"
)

#' Row labels of the seed-42 strategic evacuation table, by metric
ANNEX_EVACUATION <- c(
  decisions = "Strategic evacuation decisions",
  boarded = "Boarded",
  still_waiting_at_close = "Still waiting at the close",
  mean_wait_days = "Mean wait of the casualties boarded (days)",
  sorties_flown = "Sorties flown",
  places_empty_critical = "Critical places departing empty per sortie (mean)",
  places_empty_standard = "Standard places departing empty per sortie (mean)"
)

#' Decimal places of each row of the seed-42 strategic evacuation table
ANNEX_EVACUATION_DP <- c(decisions = 0L, boarded = 0L, still_waiting_at_close = 0L,
                         mean_wait_days = 2L, sorties_flown = 0L,
                         places_empty_critical = 1L, places_empty_standard = 1L)

#' Row labels of the seed-42 surgical load table, by metric
ANNEX_SURGICAL_LOAD <- c(
  r2b_diverted_team_off_shift = "Diverted from R2B, surgical team off shift",
  r2b_diverted_theatre_busy = "Diverted from R2B, theatre busy",
  r2b_hold_mean_beds_in_use = "R2B holding beds in use, both facilities (mean)",
  r2e_section_1_utilisation_of_open_time = "R2E section 1 utilisation of open time (%)",
  r2e_section_2_utilisation_of_open_time = "R2E section 2 utilisation of open time (%)",
  r2e_section_3_utilisation_of_open_time = "R2E section 3 utilisation of open time (%)",
  r2e_section_1_queued_share_of_open_time = "R2E section 1 open time with casualties waiting for a section (%)",
  r2e_section_2_queued_share_of_open_time = "R2E section 2 open time with casualties waiting for a section (%)",
  r2e_section_3_queued_share_of_open_time = "R2E section 3 open time with casualties waiting for a section (%)"
)

#' Decimal places of each metric of the seed-42 surgical load table
ANNEX_SURGICAL_LOAD_DP <- c(
  r2b_diverted_team_off_shift = 0L,
  r2b_diverted_theatre_busy = 0L,
  r2b_hold_mean_beds_in_use = 2L,
  r2e_section_1_utilisation_of_open_time = 1L,
  r2e_section_2_utilisation_of_open_time = 1L,
  r2e_section_3_utilisation_of_open_time = 1L,
  r2e_section_1_queued_share_of_open_time = 1L,
  r2e_section_2_queued_share_of_open_time = 1L,
  r2e_section_3_queued_share_of_open_time = 1L
)

#' Row labels of the seed-42 force regeneration table, by metric
ANNEX_FORCE <- c(
  effective_force_combat_day_0 = "Combat force, day 0",
  effective_force_combat_day_180 = "Combat force, day 180",
  effective_force_combat_day_360 = "Combat force, day 360",
  effective_force_support_day_0 = "Support force, day 0",
  effective_force_support_day_180 = "Support force, day 180",
  effective_force_support_day_360 = "Support force, day 360"
)

# ── National support base bed demand ─────────────────────────────────────────
# The census, its composition, the theatre demand owed with it and whether it
# has settled come from data/role4_demand/ (R/role4_demand.R); the response of
# demand to the forward levers comes from the evidence sets of those levers,
# which already carry the Role 4 peak, the closing 90-day mean and the
# operations owed, and from the cancellation sweep of the same directory.

#' Casualty intensities of the Role 4 demand tables, as their column headings
ROLE4_INTENSITY_HEADINGS <- c(moderate_intensity = "Moderate intensity",
                              high_intensity = "High intensity")

#' Measures of the census, as the row label prints them and the response key
ROLE4_CENSUS_MEASURES <- list(c("mean beds", "mean"), c("peak beds", "peak"),
                              c("closing 90-day mean beds", "closing_mean"))

#' Role 4 census table, by ward phase or by origin
#'
#' @param data_dir The data directory.
#' @param which `"ward"` for the census by ward phase or `"origin"` for the
#'   census by origin of the casualty.
#' @return The table lines: for the total and each part, the mean, the peak and
#'   the closing 90-day mean of the daily census at each casualty intensity.
build_role4_census <- function(data_dir, which) {
  d <- res_read("role4_demand/role4_demand_summary.csv", data_dir)
  ward_subjects <- list(c("Total", "Total"), c("Intensive care", "icu"),
                        c("Holding", "hold"))
  origin_subjects <- list(c("Total", "Total"), c("Battle injury", "Battle injury"),
                          c("Disease and non-battle injury", "Disease and non-battle injury"),
                          c("Reconstruction cohort", "Reconstruction cohort"))
  subjects <- if (which == "ward") ward_subjects else origin_subjects
  rows <- list()
  for (sub in subjects) {
    for (meas in ROLE4_CENSUS_MEASURES) {
      cells <- vapply(names(ROLE4_INTENSITY_HEADINGS), function(sc) {
        x <- d[d$scenario == sc & d$series == "census" & d$subject == sub[2] &
                 d$response == meas[2], ]
        stopifnot(nrow(x) == 1L)
        res_ci(x$mean, x$ci_lower, x$ci_upper, dp = 2L, floor0 = TRUE)
      }, character(1))
      rows[[length(rows) + 1L]] <- c(paste0(sub[1], ", ", meas[1]), cells)
    }
  }
  res_table(c(if (which == "ward") "Census by ward phase" else "Census by origin",
              unname(ROLE4_INTENSITY_HEADINGS)), rows)
}

#' Role 4 operating theatre demand table
#'
#' @param data_dir The data directory.
#' @return The table lines: the operations owed at the national support base, inside
#'   the campaign, after it and in all by the casualties it admitted, and the theatre
#'   minutes of the definitive repairs among them, at each casualty intensity.
build_role4_operations <- function(data_dir) {
  d <- res_read("role4_demand/role4_demand_summary.csv", data_dir)
  spec <- list(
    list("Operations owed within the 360 days", "operations", "Total", "total", 0L),
    list("Definitive repairs owed within the 360 days", "operations", "Definitive repair",
         "total", 0L),
    list("Debridements owed within the 360 days", "operations", "Debridement", "total", 0L),
    list("Reconstructions owed within the 360 days", "operations", "Reconstruction", "total",
         0L),
    list("Operations owed after day 360", "operations_after_horizon", "Total", "total", 0L),
    list("Operations owed by casualties admitted during the campaign", "operations_admitted",
         "Total", "total", 0L),
    list("Operations owed on the busiest day", "operations", "Total", "peak", 2L),
    list("Closing 90-day mean operations owed per day", "operations", "Total", "closing_mean",
         2L),
    list("Theatre minutes owed for definitive repairs", "theatre_minutes", "Total", "total", 0L)
  )
  rows <- lapply(spec, function(r) {
    c(r[[1]], vapply(names(ROLE4_INTENSITY_HEADINGS), function(sc) {
      x <- d[d$scenario == sc & d$series == r[[2]] & d$subject == r[[3]] &
               d$response == r[[4]], ]
      stopifnot(nrow(x) == 1L)
      res_ci(x$mean, x$ci_lower, x$ci_upper, dp = r[[5]], big = TRUE, floor0 = TRUE)
    }, character(1)))
  })
  res_table(c("Demand owed alongside the census", unname(ROLE4_INTENSITY_HEADINGS)), rows)
}

#' One row per census_tail measure of the Role 4 summary, at each intensity
#'
#' @param data_dir The data directory.
#' @param spec List of row specifications: label, measure and decimal places.
#' @param heading The table's first column heading.
#' @return The table lines.
role4_tail_table <- function(data_dir, spec, heading) {
  d <- res_read("role4_demand/role4_demand_summary.csv", data_dir)
  rows <- lapply(spec, function(r) {
    c(r[[1]], vapply(names(ROLE4_INTENSITY_HEADINGS), function(sc) {
      x <- d[d$scenario == sc & d$series == "census_tail" & d$subject == r[[2]] &
               d$response == "total", ]
      stopifnot(nrow(x) == 1L)
      res_ci(x$mean, x$ci_lower, x$ci_upper, dp = r[[3]], big = TRUE, floor0 = TRUE)
    }, character(1)))
  })
  res_table(c(heading, unname(ROLE4_INTENSITY_HEADINGS)), rows)
}

#' Role 4 load left when the campaign ends
#'
#' @param data_dir The data directory.
#' @return The table lines: the census on the campaign's last day, the days
#'   after it until the census of the casualties already admitted falls to half,
#'   to a tenth and to none of it, and the bed-days they occupy after the last
#'   day, at each casualty intensity.
build_role4_tail <- function(data_dir) {
  role4_tail_table(data_dir, list(
    list("Census on day 360", "census_end", 1L),
    list("Days after day 360 until the census halves", "days_to_half", 1L),
    list("Days after day 360 until it falls to a tenth", "days_to_tenth", 1L),
    list("Days after day 360 until the last bed empties", "days_to_empty", 1L),
    list("Bed-days occupied after day 360", "bed_days_after", 0L)
  ), "Load left when the campaign ends")
}

#' Airlift backlog left when the campaign ends and the Role 4 load it adds
#'
#' @param data_dir The data directory.
#' @return The table lines: the casualties awaiting airlift on the last day,
#'   those of them flown out and those who died first, the days until the last
#'   was flown out, and the Role 4 census once they are admitted, its highest
#'   day after the last, the days until it halves, falls to a tenth and empties,
#'   and its bed-days after the last day, at each casualty intensity.
build_role4_backlog <- function(data_dir) {
  role4_tail_table(data_dir, list(
    list("Casualties awaiting airlift on day 360", "backlog_end", 1L),
    list("Of them, flown out after day 360", "backlog_boarded", 1L),
    list("Of them, died awaiting airlift", "backlog_died", 1L),
    list("Days after day 360 until the last is flown out", "days_to_clear", 1L),
    list("Highest census after day 360", "census_peak_after_all", 1L),
    list("Days after day 360 until the census halves", "days_to_half_all", 1L),
    list("Days after day 360 until it falls to a tenth", "days_to_tenth_all", 1L),
    list("Days after day 360 until the last bed empties", "days_to_empty_all", 1L),
    list("Bed-days occupied after day 360", "bed_days_after_all", 0L)
  ), "Load once the airlift backlog is flown out")
}

#' Convalescent evacuees who returned to duty from R2E while awaiting airlift
#'
#' @param data_dir The data directory.
#' @return The table lines: the casualties evacuated for recovery beyond the
#'   theatre evacuation policy, those of them who returned to duty from R2E
#'   while awaiting airlift and their share, the recovery each served beyond the
#'   policy and the time each held a staging place from the evacuation decision,
#'   and that time summed over every casualty returned, at each casualty
#'   intensity.
#'
#' @details Each row is the Student t interval of a per-replication value. The
#'   share and the two per-casualty rows are ratios taken within each
#'   replication, the two per-casualty rows over the replications in which at
#'   least one casualty returned, which is every replication at high intensity.
build_role4_returned <- function(data_dir) {
  d <- res_read("role4_demand/role4_demand_replications.csv", data_dir)
  d <- d[d$series == "census_tail", ]
  #' One measure's per-replication totals at one intensity, in replication order
  #'
  #' @param sc Scenario key.
  #' @param m Measure name.
  #' @return Numeric vector of the measure's totals.
  per_rep <- function(sc, m) {
    x <- d[d$scenario == sc & d$subject == m, ]
    stopifnot(nrow(x) > 0L)
    x$total[order(x$replication)]
  }
  #' Print the interval of a per-replication value
  #'
  #' @param x Per-replication values.
  #' @param dp Decimal places.
  #' @return The printed interval.
  cell <- function(x, dp) {
    ci <- res_t_interval(x)
    res_ci(ci[["mean"]], ci[["lower"]], ci[["upper"]], dp = dp, big = TRUE, floor0 = TRUE)
  }
  cols <- lapply(names(ROLE4_INTENSITY_HEADINGS), function(sc) {
    evac <- per_rep(sc, "convalescent_evacuees")
    ret <- per_rep(sc, "returned_awaiting_airlift")
    beyond <- per_rep(sc, "returned_days_beyond_policy")
    held <- per_rep(sc, "returned_days_held")
    some <- ret > 0
    c(cell(evac, 1L), cell(ret, 1L), cell(100 * ret / evac, 2L),
      cell(beyond[some] / ret[some], 1L), cell(held[some] / ret[some], 1L), cell(held, 0L))
  })
  labels <- c("Casualties evacuated for recovery beyond the policy",
              "Of them, returned to duty from R2E awaiting airlift",
              "Share returned (%)",
              "Recovery served beyond the policy, per casualty returned (days)",
              "Staging place held after the evacuation decision, per casualty returned (days)",
              "Staging place held after the evacuation decision, all returned (days)")
  rows <- lapply(seq_along(labels), function(i) c(labels[i], vapply(cols, `[`, "", i)))
  res_table(c("Convalescent evacuees", unname(ROLE4_INTENSITY_HEADINGS)), rows)
}

#' Role 4 census stationarity table
#'
#' @param data_dir The data directory.
#' @return The table lines: for the total and each part of the census, the
#'   classification of its 30-day block means over the campaign, the first
#'   block from which it stays within its late band, and its late mean, at each
#'   casualty intensity.
build_role4_stability <- function(data_dir) {
  d <- res_read("role4_demand/role4_demand_stability.csv", data_dir)
  subjects <- list(c("Total", "Total"), c("Intensive care", "icu"),
                   c("Holding", "hold"), c("Battle injury", "Battle injury"),
                   c("Disease and non-battle injury", "Disease and non-battle injury"),
                   c("Reconstruction cohort", "Reconstruction cohort"))
  rows <- lapply(subjects, function(sub) {
    cells <- unlist(lapply(names(ROLE4_INTENSITY_HEADINGS), function(sc) {
      x <- d[d$scenario == sc & d$subject == sub[2], ]
      stopifnot(nrow(x) == 1L)
      c(x$stability, if (is.na(x$settles_by_block)) "none" else as.character(x$settles_by_block),
        res_num(x$late_mean, 2L))
    }))
    c(sub[1], cells)
  })
  header <- c("Census", unlist(lapply(unname(ROLE4_INTENSITY_HEADINGS), function(h) {
    paste(h, c("classification", "settles by block", "late mean beds"))
  })))
  res_table(header, rows)
}

#' Days at which the cumulative moving average of the census is read
ROLE4_CMA_DAYS <- c(30L, 90L, 180L, 360L)

#' Role 4 census cumulative moving average table
#'
#' @param data_dir The data directory.
#' @return The table lines: the cumulative moving average of the cross-replication
#'   mean total census at each reading day, at each casualty intensity.
#'
#' @details The Welch cumulative moving average, as docs/Methods.md applies it to
#'   the sustained-horizon pools, of the mean across replications of the total
#'   daily census. A series that has settled flattens; one still filling keeps
#'   rising.
build_role4_cma <- function(data_dir) {
  d <- res_read("role4_demand/role4_demand_daily.csv", data_dir)
  d <- d[d$subject == "Total", ]
  rows <- lapply(ROLE4_CMA_DAYS, function(day) {
    c(sprintf("Day %d", day), vapply(names(ROLE4_INTENSITY_HEADINGS), function(sc) {
      m <- d[d$scenario == sc, ]
      m <- m[order(m$day), ]
      res_num(mean(m$mean[m$day <= day]), 2L)
    }, character(1)))
  })
  res_table(c("Cumulative moving average of the mean total census (beds)",
              unname(ROLE4_INTENSITY_HEADINGS)), rows)
}

#' Rows of the Role 4 demand tables for the three lever evidence sets
ROLE4_LEVER_ROWS <- list(
  list("Role 4 peak beds", "role4_peak", 1L, 1),
  list("Role 4 closing 90-day mean beds", "role4_sustained", 1L, 1),
  list("Role 4 operations owed", "role4_operations", 0L, 1)
)

#' Role 4 demand against one forward lever
#'
#' @param data_dir The data directory.
#' @param which One of `"policy"`, `"establishment"`, `"saturation"` or
#'   `"cancellation"`.
#' @return The table lines: the peak, the closing 90-day mean and the operations
#'   owed at each swept value of the lever.
build_role4_levers <- function(data_dir, which) {
  if (which == "cancellation") {
    d <- res_read("role4_demand/role4_demand_reliability_summary.csv", data_dir)
    probs <- c(0, 0.05, 0.10, 0.15, 0.25, 0.40)
    spec <- list(list("Role 4 peak beds", "census", "peak", 1L),
                 list("Role 4 closing 90-day mean beds", "census", "closing_mean", 1L),
                 list("Role 4 operations owed", "operations_admitted", "total", 0L))
    rows <- lapply(spec, function(r) {
      c(r[[1]], vapply(probs, function(p) {
        x <- d[abs(d$failure_probability - p) < 1e-9 & d$series == r[[2]] &
                 d$subject == "Total" & d$response == r[[3]], ]
        stopifnot(nrow(x) == 1L)
        res_ci(x$mean, x$ci_lower, x$ci_upper, dp = r[[4]], floor0 = TRUE)
      }, character(1)))
    })
    return(res_table(c("Response", "0% (shipped)", "5%", "10%", "15%", "25%", "40%"), rows))
  }
  sweeps <- list(
    policy = list(file = "policy/policy_sweep.csv", key = "policy_days",
                  header = c("Response", "15 d", "21 d (shipped)", "30 d", "45 d", "60 d"),
                  values = c(15, 21, 30, 45, 60)),
    establishment = list(file = "policy/establishment_sweep.csv", key = "hold_beds",
                         header = c("Response", "30 beds (shipped)", "45 beds", "60 beds",
                                    "90 beds"),
                         values = c(30, 45, 60, 90)),
    saturation = list(file = "policy/saturation_sweep.csv", key = "saturation_threshold",
                      header = c("Response", "0 (disabled)", "1", "2 (shipped)", "3", "5", "8",
                                 "12", "16", "24"),
                      values = c(0, 1, 2, 3, 5, 8, 12, 16, 24))
  )
  sweep <- sweeps[[which]]
  if (is.null(sweep)) stop(sprintf("no Role 4 lever table named '%s'", which), call. = FALSE)
  arms <- lapply(sweep$values, function(v) setNames(list(v), sweep$key))
  res_sweep_table(res_read(sweep$file, data_dir), sweep$header, arms, ROLE4_LEVER_ROWS)
}

#' Closing-window utilisation at or above which a pool counts as marginal
#'
#' @details An informed estimate rather than a sourced value. A queue's wait grows
#'   steeply as utilisation approaches one, so a pool used for more than 85% of the
#'   closing 90 days has too little headroom to absorb a heavy day.
ADEQUACY_UTIL_MARGINAL <- 0.85

#' Share of the campaign a queue must stand empty for a pool to count as adequate
#'
#' @details An informed estimate. A queue occupied for more than half the campaign
#'   leaves no headroom in which it clears, whatever its trend.
ADEQUACY_EMPTY_MARGINAL <- 0.5

#' Utilisation below which an element with no queue counts as over-provisioned
#'
#' @details An informed estimate, set low because utilisation is a time average and
#'   an element needs slack to answer a surge.
ADEQUACY_UTIL_OVER <- 0.10

#' Share of the campaign a queue must stand empty for an element to count as over-provisioned
ADEQUACY_EMPTY_OVER <- 0.95

#' Mean queue at or above which an element counts as marginal
ADEQUACY_QUEUE_MARGINAL <- 0.25

#' Mean queue at or above which an element counts as inadequate
#'
#' @details One casualty waiting on average.
ADEQUACY_QUEUE_INADEQUATE <- 1

#' Mean queue below which an element with low utilisation counts as over-provisioned
ADEQUACY_QUEUE_OVER <- 0.05

#' Share of casualties requiring surgery routed past R2B at or above which it is marginal
ADEQUACY_EXPORT_MARGINAL <- 0.25

#' Share of casualties requiring surgery routed past R2B at or above which it is inadequate
ADEQUACY_EXPORT_INADEQUATE <- 0.5

#' Mean strategic evacuation backlog at or above which the airlift counts as marginal
ADEQUACY_BACKLOG_MARGINAL <- 1

#' Smallest estimated uplift, in the element's own throughput unit, that makes a drift
#' inadequate
#'
#' @details An informed estimate. A drift is classified on its interval and its size
#'   relative to its own level, so a negligible slope on a small level can be classified
#'   drifting; a verdict of inadequate whose remedy rounds to nothing is not one a planner
#'   can act on. Where the element has a throughput unit (a surgical section for the R2E
#'   theatres, a stream of one sortie per interval for the strategic airlift), a drift
#'   whose sizing estimate is below a tenth of that unit is marginal rather than
#'   inadequate. A bed pool has no per-bed throughput to size against, so its drift stays
#'   inadequate.
ADEQUACY_MATERIAL_UPLIFT <- 0.1

#' Casualties one sortie of the shipped airframe carries
#'
#' @details The critical and standard places of the C-17A in `env_data.json`.
ADEQUACY_PLACES_PER_SORTIE <- 90

#' Days between strategic evacuation sorties in the shipped configuration
ADEQUACY_SORTIE_INTERVAL_DAYS <- 7

#' R2E surgical sections in the shipped establishment
ADEQUACY_R2E_SECTIONS <- 3

#' Days of the campaign the throughput estimates are taken over
ADEQUACY_CAMPAIGN_DAYS <- 360

#' Verdict for a pool that carries a queue, a trend and a utilisation
#'
#' @param drifting Whether the pool's queue is classified drifting upward.
#' @param util Closing-window utilisation as a fraction.
#' @param empty Share of the campaign the queue stands empty, as a fraction.
#' @param material Whether a drift's estimated uplift reaches
#'   `ADEQUACY_MATERIAL_UPLIFT` of the pool's throughput unit; TRUE where the pool
#'   has none to size against.
#' @return One of `Inadequate`, `Marginal`, `Over-provisioned` and `Adequate`.
#'
#' @details Criteria, in order: a drifting queue is inadequate where its drift is
#'   material and marginal where it is not; a pool used at or
#'   above `ADEQUACY_UTIL_MARGINAL`, or whose queue stands empty for less than
#'   `ADEQUACY_EMPTY_MARGINAL` of the campaign, is marginal; a pool used below
#'   `ADEQUACY_UTIL_OVER` whose queue stands empty for at least
#'   `ADEQUACY_EMPTY_OVER` is over-provisioned; any other pool is adequate.
adequacy_pool_verdict <- function(drifting, util, empty, material = TRUE) {
  if (drifting) return(if (material) "Inadequate" else "Marginal")
  if (util >= ADEQUACY_UTIL_MARGINAL || empty < ADEQUACY_EMPTY_MARGINAL) return("Marginal")
  if (util < ADEQUACY_UTIL_OVER && empty >= ADEQUACY_EMPTY_OVER) return("Over-provisioned")
  "Adequate"
}

#' Verdict for an element measured by a mean queue and, where it has one, a utilisation
#'
#' @param queue Mean queue.
#' @param util Utilisation as a fraction, or `NA` where the element has none.
#' @return One of `Inadequate`, `Marginal`, `Over-provisioned` and `Adequate`.
#'
#' @details A mean queue at or above `ADEQUACY_QUEUE_INADEQUATE` is inadequate; one
#'   at or above `ADEQUACY_QUEUE_MARGINAL`, or a utilisation at or above
#'   `ADEQUACY_UTIL_MARGINAL`, is marginal; a utilisation below `ADEQUACY_UTIL_OVER`
#'   with a queue below `ADEQUACY_QUEUE_OVER` is over-provisioned.
adequacy_queue_verdict <- function(queue, util = NA_real_) {
  if (queue >= ADEQUACY_QUEUE_INADEQUATE) return("Inadequate")
  if (queue >= ADEQUACY_QUEUE_MARGINAL || (!is.na(util) && util >= ADEQUACY_UTIL_MARGINAL)) {
    return("Marginal")
  }
  if (!is.na(util) && util < ADEQUACY_UTIL_OVER && queue < ADEQUACY_QUEUE_OVER) {
    return("Over-provisioned")
  }
  "Adequate"
}

#' Verdict for R2B surgery from the share of casualties routed past it
#'
#' @param export Share of casualties requiring surgery diverted away from R2B, as a
#'   fraction.
#' @param util Closing-window utilisation of the R2B theatres as a fraction.
#' @return One of `Inadequate`, `Marginal`, `Over-provisioned` and `Adequate`.
#'
#' @details R2B surgery never queues, because the routing policy sends a casualty
#'   rearward when the theatre or its team is unavailable, so the shortfall shows
#'   as casualties exported. At or above `ADEQUACY_EXPORT_INADEQUATE` is
#'   inadequate; at or above `ADEQUACY_EXPORT_MARGINAL` is marginal; below
#'   `ADEQUACY_EXPORT_MARGINAL` with utilisation under `ADEQUACY_UTIL_OVER` is
#'   over-provisioned.
adequacy_export_verdict <- function(export, util) {
  if (export >= ADEQUACY_EXPORT_INADEQUATE) return("Inadequate")
  if (export >= ADEQUACY_EXPORT_MARGINAL) return("Marginal")
  if (util < ADEQUACY_UTIL_OVER) return("Over-provisioned")
  "Adequate"
}

#' Verdict for the strategic evacuation backlog
#'
#' @param drifting Whether the backlog is classified drifting upward.
#' @param level Mean backlog over the late half of the campaign.
#' @param material Whether the drift's estimated uplift reaches
#'   `ADEQUACY_MATERIAL_UPLIFT` sortie streams.
#' @return One of `Inadequate`, `Marginal` and `Adequate`.
#'
#' @details A drifting backlog is inadequate where its drift is material and
#'   marginal where it is not; a settled one at or above
#'   `ADEQUACY_BACKLOG_MARGINAL` casualties is marginal; any other is adequate.
adequacy_backlog_verdict <- function(drifting, level, material = TRUE) {
  if (drifting) return(if (material) "Inadequate" else "Marginal")
  if (level >= ADEQUACY_BACKLOG_MARGINAL) return("Marginal")
  "Adequate"
}

#' Profile key and queue-clearance label of each intensity the matrix reports
ADEQUACY_INTENSITIES <- list(
  list(profile = "moderate_intensity", label = "Moderate intensity", suffix = ""),
  list(profile = "high_intensity", label = "High intensity", suffix = "_high_intensity")
)

#' A verdict and its evidence as one matrix cell
#'
#' @param verdict The verdict.
#' @param evidence The evidence text.
#' @return The cell text.
adequacy_cell <- function(verdict, evidence) sprintf("**%s**: %s", verdict, evidence)

#' Percentage with one decimal
#'
#' @param x A fraction.
#' @return The percentage text.
adequacy_pct <- function(x) sprintf("%.1f%%", 100 * x)

#' Adequacy verdict of a bed or theatre pool at one intensity
#'
#' @param data_dir The data directory.
#' @param pool Pool name as the long-horizon series and queue clearance files print it.
#' @param int One entry of `ADEQUACY_INTENSITIES`.
#' @param queue Subject whose trend and empty share decide the verdict (default
#'   `pool`); the intensive care pool is judged on the post-operative overflow
#'   census, a casualty finding no intensive care bed being placed there rather
#'   than queued.
#' @return The matrix cell.
adequacy_pool_cell <- function(data_dir, pool, int, queue = pool) {
  st <- res_read("long_horizon/long_horizon_stability.csv", data_dir)
  r <- st[st$scenario == int$profile & st$series == "mean_queue" & st$subject == queue, ]
  if (nrow(r) != 1L) {
    stop(sprintf("expected one stability row for %s under %s, found %d", pool, int$profile,
                 nrow(r)), call. = FALSE)
  }
  series <- res_read("long_horizon/long_horizon_series.csv.gz", data_dir)
  o <- series[series$scenario == int$profile & series$series == "occupancy" &
                series$subject == pool, ]
  util <- mean(res_closing_means(o))
  qc <- res_read("time_series/queue_clearance.csv", data_dir)
  empty <- mean(qc$zero_share[qc$pool == queue & qc$intensity == int$label])
  drifting <- identical(r$stability, "drifting") && r$drift_per_block > 0
  trend <- if (drifting) sprintf("drifting, %+.1f%%/block", 100 * r$drift_per_block) else "settled"
  uplift <- if (drifting) adequacy_pool_uplift(data_dir, pool, r$slope, int) else NA_real_
  material <- is.na(uplift) || uplift >= ADEQUACY_MATERIAL_UPLIFT
  if (!material) {
    trend <- sprintf("%s, uplift %s sections, below the %s floor", trend, res_num(uplift, 2L),
                     res_num(ADEQUACY_MATERIAL_UPLIFT, 1L))
  }
  noun <- if (queue == pool) "queue" else "overflow"
  adequacy_cell(adequacy_pool_verdict(drifting, util, empty, material),
                sprintf("%s %s, used %s, %s empty %s", noun, trend, adequacy_pct(util), noun,
                        adequacy_pct(empty)))
}

#' Estimated uplift of a drifting pool in its own throughput unit
#'
#' @param data_dir The data directory.
#' @param pool Pool name.
#' @param slope Late-half slope of the pool's block means, in casualties per block.
#' @param int One entry of `ADEQUACY_INTENSITIES`.
#' @return Extra R2E surgical sections for the R2E theatres, the shortfall per day over
#'   the first surgeries delivered per day times the shipped sections, as the sizing
#'   table states it; NA for a bed pool, which has no per-bed throughput.
adequacy_pool_uplift <- function(data_dir, pool, slope, int) {
  if (!identical(pool, "R2E operating theatres")) return(NA_real_)
  sr <- res_read(res_file("surgical_teams/surgical_team_sweep_replications", int$suffix),
                 data_dir)
  delivered <- mean(sr$r2e_first_surgeries[sr$arm == "R2E 3, R2B 1"]) / ADEQUACY_CAMPAIGN_DAYS
  ADEQUACY_R2E_SECTIONS * (slope / LOAD_BLOCK_DAYS) / delivered
}

#' Adequacy verdict of a transport holder at one intensity
#'
#' @param data_dir The data directory.
#' @param holders The holder names whose worst case decides the verdict.
#' @param int One entry of `ADEQUACY_INTENSITIES`.
#' @return The matrix cell.
adequacy_holder_cell <- function(data_dir, holders, int) {
  d <- res_read("scenarios/scenario_transport_holders.csv", data_dir)
  d <- d[d$scenario == int$profile & d$holder %in% holders, ]
  if (nrow(d) != length(holders)) {
    stop(sprintf("expected %d holder rows under %s, found %d", length(holders), int$profile,
                 nrow(d)), call. = FALSE)
  }
  verdicts <- mapply(adequacy_queue_verdict, d$q_mean, d$util_mean)
  order <- c("Inadequate", "Marginal", "Adequate", "Over-provisioned")
  worst <- order[min(match(verdicts, order))]
  adequacy_cell(worst, sprintf("used %s, mean queue %s", adequacy_pct(max(d$util_mean)),
                               res_num(max(d$q_mean), 2L)))
}

#' Adequacy verdict of the R1 staff at one intensity
#'
#' @param data_dir The data directory.
#' @param int One entry of `ADEQUACY_INTENSITIES`.
#' @return The matrix cell, decided by the longest mean queue of any R1 staff resource.
adequacy_r1_cell <- function(data_dir, int) {
  d <- res_read("scenarios/scenario_comparison_queues.csv", data_dir)
  d <- d[d$scenario == int$profile & grepl("^c_r1_", d$resource), ]
  if (nrow(d) == 0L) stop(sprintf("no R1 staff queues under %s", int$profile), call. = FALSE)
  q <- max(d$mean_q)
  adequacy_cell(adequacy_queue_verdict(q), sprintf("longest R1 staff queue %s", res_num(q, 2L)))
}

#' Adequacy verdict of R2B surgery at one intensity
#'
#' @param data_dir The data directory.
#' @param int One entry of `ADEQUACY_INTENSITIES`.
#' @return The matrix cell, decided by the share of casualties requiring surgery routed
#'   past R2B and the R2B theatres' utilisation.
adequacy_r2b_surgery_cell <- function(data_dir, int) {
  hw <- res_read(res_file("hold_window/hold_window_replications", int$suffix), data_dir)
  hw <- hw[hw$window_min == 60, ]
  diverted <- hw$diverted_offshift + hw$diverted_busy
  export <- mean(diverted / (diverted + hw$r2b_surgeries))
  series <- res_read("long_horizon/long_horizon_series.csv.gz", data_dir)
  o <- series[series$scenario == int$profile & series$series == "occupancy" &
                series$subject == "R2B operating theatres", ]
  util <- mean(res_closing_means(o))
  adequacy_cell(adequacy_export_verdict(export, util),
                sprintf("%s of casualties requiring surgery routed past, theatres used %s",
                        adequacy_pct(export), adequacy_pct(util)))
}

#' Adequacy verdict of the strategic airlift at one intensity
#'
#' @param data_dir The data directory.
#' @param int One entry of `ADEQUACY_INTENSITIES`.
#' @return The matrix cell, decided by the evacuation backlog's classification and level.
adequacy_airlift_cell <- function(data_dir, int) {
  st <- res_read("long_horizon/long_horizon_stability.csv", data_dir)
  r <- st[st$scenario == int$profile & st$series == "evac_backlog", ]
  if (nrow(r) != 1L) {
    stop(sprintf("expected one backlog row under %s, found %d", int$profile, nrow(r)),
         call. = FALSE)
  }
  drifting <- identical(r$stability, "drifting") && r$drift_per_block > 0
  trend <- if (drifting) sprintf("drifting, %+.1f%%/block", 100 * r$drift_per_block) else "settled"
  per_stream <- ADEQUACY_PLACES_PER_SORTIE / ADEQUACY_SORTIE_INTERVAL_DAYS
  uplift <- (r$slope / LOAD_BLOCK_DAYS) / per_stream
  material <- uplift >= ADEQUACY_MATERIAL_UPLIFT
  if (drifting && !material) {
    trend <- sprintf("%s, uplift %s sortie streams, below the %s floor", trend,
                     res_num(uplift, 2L), res_num(ADEQUACY_MATERIAL_UPLIFT, 1L))
  }
  adequacy_cell(adequacy_backlog_verdict(drifting, r$late_mean, material),
                sprintf("backlog %s, late-half mean %s awaiting a sortie", trend,
                        res_num(r$late_mean, 1L)))
}

#' Role 4 cell: demand stated, adequacy not assessed
#'
#' @param data_dir The data directory.
#' @param int One entry of `ADEQUACY_INTENSITIES`.
#' @return The matrix cell: the model sets the demand on the national support base and
#'   gives it no capacity, so no verdict is possible.
adequacy_role4_cell <- function(data_dir, int) {
  d <- res_read("role4_demand/role4_demand_summary.csv", data_dir)
  d <- d[d$scenario == int$profile & d$series == "census" & d$subject == "Total" &
           d$response == "peak", ]
  total <- d$mean
  sprintf("**Not assessed**: demand only, peak census %s beds", res_num(total, 0L, big = TRUE))
}

#' Integral evacuation holders whose worst verdict the matrix reports
INTEGRAL_HOLDERS <- c("R2B evacuation crews", "R2E evacuation sections")

#' Adequacy matrix: a verdict and its evidence for each element at each intensity
#'
#' @param data_dir The data directory.
#' @return The table lines.
#'
#' @details The criteria are the `ADEQUACY_*` constants above, stated in
#'   docs/Methods.md and asserted equal to its marker comments by
#'   tests/checks/check_planning_implications.R. Role 4 carries no verdict because the
#'   model reports the demand placed on the national support base and assigns it no
#'   capacity.
build_adequacy_matrix <- function(data_dir) {
  #' One cell per intensity
  #'
  #' @param f A function of one intensity returning a cell.
  #' @return The two cells.
  cells <- function(f) vapply(ADEQUACY_INTENSITIES, f, character(1))
  #' One pool's cells
  #'
  #' @param name The pool name.
  #' @return The two cells.
  pool <- function(name) cells(function(i) adequacy_pool_cell(data_dir, name, i))
  rows <- list(
    c("R1", cells(function(i) adequacy_r1_cell(data_dir, i))),
    c("Shared transport fleets",
      cells(function(i) adequacy_holder_cell(data_dir, c("PMV Ambulance fleet", "HX2 40M fleet"),
                                             i))),
    c("Integral evacuation elements",
      cells(function(i) adequacy_holder_cell(data_dir, INTEGRAL_HOLDERS, i))),
    c("R2B surgery", cells(function(i) adequacy_r2b_surgery_cell(data_dir, i))),
    c("R2B holding", pool("R2B holding beds")),
    c("R2E theatres and surgical teams", pool("R2E operating theatres")),
    c("R2E intensive care",
      cells(function(i) adequacy_pool_cell(data_dir, "R2E intensive care", i,
                                           queue = "R2E post-operative overflow"))),
    c("R2E holding", pool("R2E holding beds")),
    c("Strategic airlift", cells(function(i) adequacy_airlift_cell(data_dir, i))),
    c("Role 4", cells(function(i) adequacy_role4_cell(data_dir, i)))
  )
  res_table(c("Element", "Moderate intensity", "High intensity"), rows)
}

#' Zero crossing of a straight line through a sweep's shortfall per day
#'
#' @param units Swept unit counts.
#' @param shortfall Shortfall per day at each count.
#' @return The count at which the fitted line reaches zero, or `NA` when the fitted
#'   shortfall does not fall as units are added.
adequacy_zero_crossing <- function(units, shortfall) {
  fit <- stats::lm(shortfall ~ units)
  b <- unname(stats::coef(fit))
  if (!is.finite(b[2]) || b[2] >= 0) return(NA_real_)
  -b[1] / b[2]
}

#' Late-campaign shortfall per day of one pool at one intensity
#'
#' @param data_dir The data directory.
#' @param series,subject The stability file's series and subject keys.
#' @param int One entry of `ADEQUACY_INTENSITIES`.
#' @return The slope of the late-half block means divided by the block length.
adequacy_shortfall <- function(data_dir, series, subject, int) {
  st <- res_read("long_horizon/long_horizon_stability.csv", data_dir)
  r <- st[st$scenario == int$profile & st$series == series & st$subject == subject, ]
  if (nrow(r) != 1L) {
    stop(sprintf("expected one stability row for %s %s under %s, found %d", series, subject,
                 int$profile, nrow(r)), call. = FALSE)
  }
  r$slope / LOAD_BLOCK_DAYS
}

#' Sweep result text for a swept establishment
#'
#' @param st The sweep's stability file, with `arm`, `shortfall_per_day` and `stability`.
#' @param units Swept unit count of each row of `st`, in row order.
#' @param noun The unit name.
#' @return Text stating the shortfall per day across the sweep, whether any count settles,
#'   and the count at which a straight line through the shortfalls reaches zero.
adequacy_sweep_text <- function(st, units, noun) {
  settled <- any(st$stability != "drifting")
  zero <- adequacy_zero_crossing(units, st$shortfall_per_day)
  sprintf("Measured: %s per day from %s at %s %s to %s at %s; %s; line reaches zero near %s",
          "shortfall", res_num(st$shortfall_per_day[1], 2L), res_num(units[1], 0L), noun,
          res_num(st$shortfall_per_day[length(units)], 2L), res_num(units[length(units)], 0L),
          if (settled) "a count settles" else "no tested count settles",
          if (is.na(zero)) "never" else sprintf("%s %s", res_num(zero, 0L), noun))
}

#' Sizing rows for the elements the matrix finds inadequate
#'
#' @param data_dir The data directory.
#' @return The table lines.
#'
#' @details Each row is an element and intensity whose matrix verdict is
#'   `Inadequate`; a matrix cell with no sizing rule stops the build so a new verdict
#'   cannot go unsized. The shortfall per day is the late-half slope of the block
#'   means over the block length, or for R2B surgery the casualties routed past per
#'   day. The estimated uplift divides it by the delivered throughput per day, as a
#'   share of today's throughput and, where the establishment is a count of sections
#'   or sorties, as extra units. The sweep column states what the sweeps measured,
#'   or the measurement that remains to be made.
build_adequacy_sizing <- function(data_dir) {
  rows <- list()
  for (int in ADEQUACY_INTENSITIES) {
    sfx <- int$suffix
    hw <- res_read(res_file("hold_window/hold_window_replications", sfx), data_dir)
    hw <- hw[hw$window_min == 60, ]
    sr <- res_read(res_file("surgical_teams/surgical_team_sweep_replications", sfx), data_dir)
    st_s <- res_read(res_file("surgical_teams/surgical_team_sweep_stability", sfx), data_dir)
    #' Case label of a sizing row
    #'
    #' @param element The element name.
    #' @return The element with this intensity.
    case <- function(element) paste0(element, ", ", tolower(int$label))
    #' The verdict a matrix cell opens with
    #'
    #' @param txt The cell text.
    #' @return The verdict.
    verdict <- function(txt) sub("^\\*\\*([^*]+)\\*\\*.*$", "\\1", txt)
    fleets <- c("PMV Ambulance fleet", "HX2 40M fleet")
    if (verdict(adequacy_holder_cell(data_dir, fleets, int)) == "Inadequate") {
      ts <- res_read(paste0("sweeps/", res_file("transport_capacity_by_fleet_size", sfx)),
                     data_dir)
      amb <- ts[ts$vehicle == "PMVAmb", ]
      amb <- amb[order(amb$qty), ]
      enough <- amb$qty[amb$mean_q < ADEQUACY_QUEUE_INADEQUATE]
      #' The ambulance fleet's mean queue at one fleet size
      #'
      #' @param q Fleet size.
      #' @return The formatted mean queue.
      at <- function(q) res_num(amb$mean_q[amb$qty == q], 2L)
      rows[[length(rows) + 1L]] <- c(
        case("Shared transport fleets"), "not a growing backlog", "not applicable",
        if (length(enough)) sprintf("%d ambulances", min(enough)) else "beyond the fleets swept",
        sprintf("Measured: ambulance queue %s at three vehicles and %s at four", at(3), at(4))
      )
    }
    if (verdict(adequacy_r2b_surgery_cell(data_dir, int)) == "Inadequate") {
      exported <- mean(hw$diverted_offshift + hw$diverted_busy) / ADEQUACY_CAMPAIGN_DAYS
      delivered <- mean(hw$r2b_surgeries) / ADEQUACY_CAMPAIGN_DAYS
      two <- sr[sr$arm == "R2E 3, R2B 2", ]
      one <- sr[sr$arm == "R2E 3, R2B 1", ]
      sweep <- sprintf(paste("Measured: casualties routed past per run fall from %s to %s",
                             "with a second section per unit"),
                       res_num(mean(one$diverted_offshift + one$diverted_busy), 0L, big = TRUE),
                       res_num(mean(two$diverted_offshift + two$diverted_busy), 0L, big = TRUE))
      rows[[length(rows) + 1L]] <- c(
        case("R2B surgery"), res_num(exported, 2L),
        res_num(delivered, 2L),
        sprintf("%s of today's output", adequacy_pct(exported / delivered)), sweep
      )
    }
    if (verdict(adequacy_pool_cell(data_dir, "R2E operating theatres", int)) == "Inadequate") {
      short <- adequacy_shortfall(data_dir, "mean_queue", "R2E operating theatres", int)
      base <- sr[sr$arm == "R2E 3, R2B 1", ]
      delivered <- mean(base$r2e_first_surgeries) / ADEQUACY_CAMPAIGN_DAYS
      arms <- st_s[grepl("^R2E [0-9], R2B 1$", st_s$arm), ]
      units <- as.numeric(sub("^R2E ([0-9]).*$", "\\1", arms$arm))
      rows[[length(rows) + 1L]] <- c(
        case("R2E theatres and surgical teams"),
        res_num(short, 2L), res_num(delivered, 2L),
        sprintf("%s of today's output, %s extra sections", adequacy_pct(short / delivered),
                res_num(ADEQUACY_R2E_SECTIONS * short / delivered, 1L)),
        adequacy_sweep_text(arms, units, "sections")
      )
    }
    if (verdict(adequacy_pool_cell(data_dir, "R2E intensive care", int,
                                   queue = "R2E post-operative overflow")) == "Inadequate") {
      short <- adequacy_shortfall(data_dir, "mean_queue", "R2E post-operative overflow", int)
      ib <- res_read(res_file("icu_beds/icu_bed_sweep_stability", sfx), data_dir)
      ib <- ib[ib$pool == "R2E post-operative overflow", ]
      units <- as.numeric(sub("^([0-9]+) beds$", "\\1", ib$arm))
      rows[[length(rows) + 1L]] <- c(
        case("R2E intensive care"), res_num(short, 2L),
        "not measured per bed", "not estimable from a per-bed throughput; see sweep",
        adequacy_sweep_text(ib, units, "beds")
      )
    }
    if (verdict(adequacy_pool_cell(data_dir, "R2E holding beds", int)) == "Inadequate") {
      short <- adequacy_shortfall(data_dir, "mean_queue", "R2E holding beds", int)
      rows[[length(rows) + 1L]] <- c(
        case("R2E holding"), res_num(short, 2L),
        "not measured per bed", "not estimable from a per-bed throughput",
        adequacy_grid_text(data_dir, "establishment_sweep_high_intensity",
                           "holding establishment by policy grid")
      )
    }
    if (verdict(adequacy_airlift_cell(data_dir, int)) == "Inadequate") {
      short <- adequacy_shortfall(data_dir, "evac_backlog", "system", int)
      per_stream <- ADEQUACY_PLACES_PER_SORTIE / ADEQUACY_SORTIE_INTERVAL_DAYS
      rows[[length(rows) + 1L]] <- c(
        case("Strategic airlift"), res_num(short, 2L),
        res_num(per_stream, 2L),
        sprintf("%s extra sortie streams of one sortie per interval",
                res_num(short / per_stream, 1L)),
        adequacy_grid_text(data_dir, POLICY_INTERVAL_GRID_STEM,
                           "sortie interval, policy and holding grid")
      )
    }
  }
  res_table(c("Case", "Shortfall per day", "Delivered per day", "Estimated uplift",
              "Sweep evidence"), rows)
}

#' Sweep evidence text for a cell the policy grids measure
#'
#' @param data_dir The data directory.
#' @param stem Stem of the grid's evidence files under `data/policy/`.
#' @param label Name of the grid in the text.
#' @return The text: how many of the grid's cells hold the R2E pools
#'   (res_cell_holds()).
adequacy_grid_text <- function(data_dir, stem, label) {
  r <- res_read(paste0("policy/", stem, "_replications.csv"), data_dir)
  cols <- intersect(c("sortie_interval", "policy_days", "hold_beds"), names(r))
  cell <- do.call(paste, c(r[cols], sep = "/"))
  holds <- vapply(split(r, cell), res_cell_holds, logical(1))
  sprintf("Measured: in the %s %d of %d cells hold the R2E pools", label, sum(holds),
          length(holds))
}

#' The grid at high intensity, as `build_policy_grid()` reads it
#'
#' @param data_dir The data directory.
#' @return The table lines.
build_policy_establishment_high <- function(data_dir) {
  build_policy_grid(data_dir, "establishment_sweep_high_intensity")
}

#' Stability counts of the high-intensity grid
#'
#' @param data_dir The data directory.
#' @return The table lines.
build_policy_establishment_high_stability <- function(data_dir) {
  build_policy_grid_stability(data_dir, "establishment_sweep_high_intensity")
}

#' Paired differences of the high-intensity grid
#'
#' @param data_dir The data directory.
#' @return The table lines.
build_policy_establishment_high_paired <- function(data_dir) {
  build_policy_grid_paired(data_dir, "establishment_sweep_high_intensity")
}

#' Stem of the moderate-intensity grid's evidence files
POLICY_GRID_MODERATE_STEM <- "establishment_sweep_moderate_grid"

#' Largest policy that holds the R2E pools, by establishment
#'
#' @param data_dir The data directory.
#' @param stem Stem of the grid's evidence files under `data/policy/`.
#' @return The table lines: for each establishment, the largest swept policy at
#'   which no R2E pool was still growing across the cell
#'   (res_cell_holds()), the returns to duty at that
#'   policy, the paired gain over the shipped policy and establishment, and the
#'   paired gain of the beds added beyond the shipped establishment at that same
#'   policy.
#'
#' @details A policy is stable at an establishment when no R2E pool is still
#'   growing across the cell's replications; the largest stable policy is the
#'   greatest swept value for which that holds, so a stable value beyond an
#'   unstable one is not skipped to.
#'
#'   The gain over the shipped setting combines the policy's effect with the beds'.
#'   The added beds' own effect is the cell against the same policy at the shipped
#'   establishment, paired by replication (res_cell_pair()); dividing the combined
#'   gain by the beds added would credit the beds with the policy's effect.
build_policy_grid_largest_stable <- function(data_dir, stem) {
  r <- res_read(paste0("policy/", stem, "_replications.csv"), data_dir)
  s <- res_read(paste0("policy/", stem, ".csv"), data_dir)
  p <- res_read(paste0("policy/", stem, "_paired.csv"), data_dir)
  base_beds <- POLICY_GRID_BASELINE_BEDS
  rows <- lapply(sort(unique(r$hold_beds)), function(b) {
    cell <- r[r$hold_beds == b, ]
    stable <- vapply(sort(unique(cell$policy_days)), function(d) {
      res_cell_holds(cell[cell$policy_days == d, ])
    }, logical(1))
    days <- sort(unique(cell$policy_days))
    if (!any(stable)) return(c(as.character(b), "none in the grid", "not applicable",
                               "not applicable", "not applicable"))
    best <- max(days[stable])
    rtd <- res_row(s, "total_rtd", policy_days = best, hold_beds = b)
    arm <- sprintf("%dd_%db", best, b)
    gain <- if (arm == sprintf("%dd_%db", POLICY_GRID_BASELINE_DAYS, base_beds)) {
      "0 (the shipped setting)"
    } else {
      g <- p[p$to == arm & p$response == "total_rtd", ]
      paste0(sprintf("%s [%s, %s]", res_num(g$difference, 1L, TRUE, TRUE),
                     res_num(g$ci_lower, 1L, TRUE, TRUE), res_num(g$ci_upper, 1L, TRUE, TRUE)),
             res_holm_mark(g))
    }
    beds_gain <- if (b > base_beds) {
      res_cell_pair(r, "total_rtd", best, base_beds, b)
    } else "not applicable"
    c(as.character(b), sprintf("%d d", best),
      res_ci(rtd$mean, rtd$ci_lower, rtd$ci_upper, dp = 1L, big = TRUE), gain, beds_gain)
  })
  res_table(c("Holding beds", "Largest policy holding the R2E pools",
              "Returns to duty there", "Paired gain over 21 d and 30 beds",
              "Gain of the added beds at that policy"), rows)
}

#' Paired difference between two holding establishments at one policy
#'
#' @param r A grid's per-replication responses.
#' @param response Response column.
#' @param days The policy, in days.
#' @param from_beds,to_beds The establishments compared.
#' @return The mean difference `to_beds` minus `from_beds` with its 95% Student t
#'   interval across replications, formatted with signs.
res_cell_pair <- function(r, response, days, from_beds, to_beds) {
  a <- r[r$policy_days == days & r$hold_beds == from_beds, c("replication", response)]
  b <- r[r$policy_days == days & r$hold_beds == to_beds, c("replication", response)]
  m <- merge(a, b, by = "replication", suffixes = c("_from", "_to"))
  d <- m[[paste0(response, "_to")]] - m[[paste0(response, "_from")]]
  h <- stats::qt(0.975, length(d) - 1L) * stats::sd(d) / sqrt(length(d))
  sprintf("%s [%s, %s]", res_num(mean(d), 1L, TRUE, TRUE), res_num(mean(d) - h, 1L, TRUE, TRUE),
          res_num(mean(d) + h, 1L, TRUE, TRUE))
}

#' Stem of the high-intensity sortie interval grid's evidence files
POLICY_INTERVAL_GRID_STEM <- "interval_sweep_high_intensity"

#' Label of one cell of the sortie interval grid
#'
#' @param interval Interval between sorties, in days.
#' @param policy Evacuation policy, in days.
#' @param beds R2E holding beds.
#' @return The cell label.
interval_grid_label <- function(interval, policy, beds) {
  sprintf("%d d interval, %d d policy, %d beds", interval, policy, beds)
}

#' Cells of the sortie interval grid in reading order
#'
#' @param d Frame carrying `sortie_interval`, `policy_days` and `hold_beds`.
#' @return The distinct cells, ordered by interval, policy and establishment.
interval_grid_keys <- function(d) {
  keys <- unique(d[, c("sortie_interval", "policy_days", "hold_beds")])
  keys[order(keys$sortie_interval, keys$policy_days, keys$hold_beds), ]
}

#' R2E queues and the stability count of the sortie interval grid
#'
#' @param data_dir The data directory.
#' @param stem Stem of the grid's evidence files under `data/policy/`.
#' @return The table lines: for each cell the closing-window R2E holding queue
#'   and post-operative overflow census, and whether the cell holds the R2E
#'   pools (res_cell_holds()).
build_interval_grid <- function(data_dir, stem) {
  d <- res_read(paste0("policy/", stem, ".csv"), data_dir)
  r <- res_read(paste0("policy/", stem, "_replications.csv"), data_dir)
  keys <- interval_grid_keys(d)
  rows <- lapply(seq_len(nrow(keys)), function(i) {
    k <- keys[i, ]
    #' One response cell of the grid's current row
    #'
    #' @param resp Response key.
    #' @return The cell text.
    cell <- function(resp) {
      x <- res_row(d, resp, sortie_interval = k$sortie_interval, policy_days = k$policy_days,
                   hold_beds = k$hold_beds)
      res_ci(x$mean, x$ci_lower, x$ci_upper, dp = 1L, big = TRUE, floor0 = TRUE)
    }
    x <- r[r$sortie_interval == k$sortie_interval & r$policy_days == k$policy_days &
             r$hold_beds == k$hold_beds, ]
    c(interval_grid_label(k$sortie_interval, k$policy_days, k$hold_beds),
      cell("hold_mean_queue"), cell("overflow_r2e_post_op"),
      if (res_cell_holds(x)) "all hold" else "at least one growing")
  })
  res_table(c("Interval, policy and holding beds", "R2E hold mean queue",
              "R2E post-operative overflow census", "Pools"), rows)
}

#' Evacuation wait by airlift channel across the sortie interval grid
#'
#' @param data_dir The data directory.
#' @param stem Stem of the grid's evidence files under `data/policy/`.
#' @return The table lines: for each cell the mean wait of the casualties who
#'   boarded on the critical and the standard channel, and the casualties of each
#'   channel still waiting at the close.
build_interval_grid_wait <- function(data_dir, stem) {
  d <- res_read(paste0("policy/", stem, ".csv"), data_dir)
  keys <- interval_grid_keys(d)
  cols <- list(list("mean_wait_critical", 2L), list("mean_wait_standard", 2L),
               list("queued_critical", 1L), list("queued_standard", 1L))
  rows <- lapply(seq_len(nrow(keys)), function(i) {
    k <- keys[i, ]
    cells <- vapply(cols, function(cl) {
      x <- res_row(d, cl[[1]], sortie_interval = k$sortie_interval, policy_days = k$policy_days,
                   hold_beds = k$hold_beds)
      res_ci(x$mean, x$ci_lower, x$ci_upper, dp = cl[[2]], big = TRUE, floor0 = TRUE)
    }, character(1))
    c(interval_grid_label(k$sortie_interval, k$policy_days, k$hold_beds), cells)
  })
  res_table(c("Interval, policy and holding beds", "Mean wait, critical channel (days)",
              "Mean wait, standard channel (days)", "Still waiting, critical channel",
              "Still waiting, standard channel"), rows)
}

#' Outcomes across the sortie interval grid
#'
#' @param data_dir The data directory.
#' @param stem Stem of the grid's evidence files under `data/policy/`.
#' @return The table lines: for each cell returns to duty, died of wounds and the
#'   Role 4 peak and closing mean beds.
build_interval_grid_outcomes <- function(data_dir, stem) {
  d <- res_read(paste0("policy/", stem, ".csv"), data_dir)
  keys <- interval_grid_keys(d)
  cols <- list(list("total_rtd", 1L), list("total_dow", 1L), list("role4_peak", 1L),
               list("role4_sustained", 1L))
  rows <- lapply(seq_len(nrow(keys)), function(i) {
    k <- keys[i, ]
    cells <- vapply(cols, function(cl) {
      x <- res_row(d, cl[[1]], sortie_interval = k$sortie_interval, policy_days = k$policy_days,
                   hold_beds = k$hold_beds)
      res_ci(x$mean, x$ci_lower, x$ci_upper, dp = cl[[2]], big = TRUE, floor0 = TRUE)
    }, character(1))
    c(interval_grid_label(k$sortie_interval, k$policy_days, k$hold_beds), cells)
  })
  res_table(c("Interval, policy and holding beds", "Returns to duty", "Died of wounds",
              "Role 4 peak beds", "Role 4 closing mean beds"), rows)
}

#' Paired differences of the sortie interval grid against the shipped cell
#'
#' @param data_dir The data directory.
#' @param stem Stem of the grid's evidence files under `data/policy/`.
#' @return The table lines: for each cell other than the baseline, the paired
#'   difference in returns to duty, died of wounds and Role 4 peak beds with its
#'   95% interval.
build_interval_grid_paired <- function(data_dir, stem) {
  d <- res_read(paste0("policy/", stem, "_paired.csv"), data_dir)
  arms <- unique(d$to)
  parts <- regmatches(arms, regexec("^([0-9]+)s_([0-9]+)d_([0-9]+)b$", arms))
  key <- do.call(rbind, lapply(parts, function(p) as.integer(p[2:4])))
  arms <- arms[order(key[, 1], key[, 2], key[, 3])]
  cols <- c("total_rtd", "total_dow", "role4_peak")
  rows <- lapply(arms, function(a) {
    cells <- vapply(cols, function(cl) {
      x <- d[d$to == a & d$response == cl, ]
      stopifnot(nrow(x) == 1L)
      paste0(sprintf("%s [%s, %s]", res_num(x$difference, 1L, TRUE, TRUE),
                     res_num(x$ci_lower, 1L, TRUE, TRUE), res_num(x$ci_upper, 1L, TRUE, TRUE)),
             res_holm_mark(x))
    }, character(1))
    p <- as.integer(regmatches(a, regexec("^([0-9]+)s_([0-9]+)d_([0-9]+)b$", a))[[1]][2:4])
    c(interval_grid_label(p[1], p[2], p[3]), cells)
  })
  res_table(c("Interval, policy and holding beds", "Returns to duty", "Died of wounds",
              "Role 4 peak beds"), rows)
}

#' Policy of the grid's paired baseline arm, in days
POLICY_GRID_BASELINE_DAYS <- 21L

#' Holding establishment of the grid's paired baseline arm, in beds
POLICY_GRID_BASELINE_BEDS <- 30L

#' Tables registered for the planning paper alone
#'
#' @details The adequacy matrix and its sizing table interpret the results paper's
#'   measurements, so the results paper does not print them; the planning paper does.
PLANNING_ONLY_TABLES <- c("adequacy_matrix", "adequacy_sizing")

#' Registry of generated tables
#'
#' @details Each entry is a function of the data directory returning the lines
#'   of one table. The names are the ones a `GEN` marker in docs/Results.md
#'   uses.
RESULTS_TABLES <- list(
  scenario_totals = build_scenario_totals,
  scenario_queue = build_scenario_queue,
  flow_outcomes = build_flow_outcomes,
  flow_echelons = build_flow_echelons,
  long_horizon_stability = build_long_horizon_stability,
  load_demand = build_load_demand,
  load_shortfall = build_load_shortfall,
  hold_threshold_beds = function(dd) build_hold_threshold(dd, "beds"),
  hold_threshold_threshold = function(dd) build_hold_threshold(dd, "threshold"),
  hold_window = build_hold_window,
  hold_window_high = function(dd) build_hold_window(dd, "_high_intensity"),
  hold_threshold_beds_high = function(dd) build_hold_threshold(dd, "beds", "_high_intensity"),
  hold_threshold_threshold_high = function(dd) {
    build_hold_threshold(dd, "threshold", "_high_intensity")
  },
  saturation_high = function(dd) build_saturation(dd, "_high_intensity"),
  casualty_surge_high = function(dd) build_casualty_surge(dd, "_high_intensity"),
  casualty_surge_size_high = function(dd) build_casualty_surge_size(dd, "_high_intensity"),
  airlift_collapse_high = function(dd) build_airlift_collapse(dd, "_high_intensity"),
  icu_gate_high = function(dd) build_icu_gate(dd, "_high_intensity"),
  icu_gate_pathways_high = function(dd) build_icu_gate_pathways(dd, "_high_intensity"),
  transport = function(dd) build_transport(dd, FALSE),
  transport_high = function(dd) build_transport(dd, TRUE),
  transport_holders = build_transport_holders,
  forward_hold = build_forward_hold,
  policy = build_policy,
  establishment = build_establishment,
  surgical_team = build_surgical_team,
  surgical_team_high = function(dd) build_surgical_team(dd, "_high_intensity"),
  surgical_team_paired = build_surgical_team_paired,
  surgical_team_paired_high = function(dd) build_surgical_team_paired(dd, "_high_intensity"),
  icu_bed = build_icu_bed,
  icu_bed_high = function(dd) build_icu_bed(dd, "_high_intensity"),
  icu_bed_paired = build_icu_bed_paired,
  icu_bed_paired_high = function(dd) build_icu_bed_paired(dd, "_high_intensity"),
  ot_bed = build_ot_bed,
  ot_bed_high = function(dd) build_ot_bed(dd, "_high_intensity"),
  ot_bed_paired = build_ot_bed_paired,
  ot_bed_paired_high = function(dd) build_ot_bed_paired(dd, "_high_intensity"),
  r2b_theatre = build_r2b_theatre,
  r2b_theatre_high = function(dd) build_r2b_theatre(dd, "_high_intensity"),
  r2b_theatre_paired = build_r2b_theatre_paired,
  r2b_theatre_paired_high = function(dd) build_r2b_theatre_paired(dd, "_high_intensity"),
  surgical_package = build_surgical_package,
  surgical_package_paired = build_surgical_package_paired,
  surgical_package_paired_steps = function(dd) build_surgical_package_paired(dd, FALSE),
  post_op_capacity = function(dd) build_post_op(dd, POST_OP_CARE_COLUMNS),
  post_op_capacity_outcomes = function(dd) build_post_op(dd, POST_OP_OUTCOME_COLUMNS),
  post_op_capacity_paired = function(dd) build_post_op_paired(dd, POST_OP_BASELINE),
  post_op_capacity_paired_surgery = function(dd) build_post_op_paired(dd, POST_OP_SURGERY),
  airlift_places = build_airlift_places,
  airlift_places_high = function(dd) build_airlift_places(dd, "_high_intensity"),
  airlift_places_paired = build_airlift_places_paired,
  airlift_places_paired_high = function(dd) build_airlift_places_paired(dd, "_high_intensity"),
  airlift_places_role4 = build_airlift_places_role4,
  airlift_places_role4_high = function(dd) build_airlift_places_role4(dd, "_high_intensity"),
  triage_split = build_triage_split,
  triage_split_high = function(dd) build_triage_split(dd, "_high_intensity"),
  triage_split_paired = build_triage_split_paired,
  triage_split_paired_high = function(dd) build_triage_split_paired(dd, "_high_intensity"),
  post_definitive = build_post_definitive,
  post_definitive_high = function(dd) build_post_definitive(dd, "_high_intensity"),
  post_definitive_paired = build_post_definitive_paired,
  post_definitive_paired_high = function(dd) build_post_definitive_paired(dd, "_high_intensity"),
  evac_delay = build_evac_delay,
  evac_delay_high = function(dd) build_evac_delay(dd, "_high_intensity"),
  evac_delay_paired = build_evac_delay_paired,
  evac_delay_paired_high = function(dd) build_evac_delay_paired(dd, "_high_intensity"),
  okinawa_flow = build_okinawa_flow,
  okinawa_flow_paired = build_okinawa_flow_paired,
  dcs_rate = build_dcs_rate,
  dcs_rate_high = function(dd) build_dcs_rate(dd, "_high_intensity"),
  dcs_rate_paired = build_dcs_rate_paired,
  dcs_rate_paired_high = function(dd) build_dcs_rate_paired(dd, "_high_intensity"),
  policy_establishment_high = build_policy_establishment_high,
  policy_establishment_high_stability = build_policy_establishment_high_stability,
  policy_establishment_high_paired = build_policy_establishment_high_paired,
  policy_grid_largest_high = function(dd) {
    build_policy_grid_largest_stable(dd, "establishment_sweep_high_intensity")
  },
  policy_establishment_moderate = function(dd) build_policy_grid(dd, POLICY_GRID_MODERATE_STEM),
  policy_establishment_moderate_stability = function(dd) {
    build_policy_grid_stability(dd, POLICY_GRID_MODERATE_STEM)
  },
  policy_establishment_moderate_paired = function(dd) {
    build_policy_grid_paired(dd, POLICY_GRID_MODERATE_STEM)
  },
  interval_grid_high = function(dd) build_interval_grid(dd, POLICY_INTERVAL_GRID_STEM),
  interval_grid_high_wait = function(dd) build_interval_grid_wait(dd, POLICY_INTERVAL_GRID_STEM),
  interval_grid_high_outcomes = function(dd) {
    build_interval_grid_outcomes(dd, POLICY_INTERVAL_GRID_STEM)
  },
  interval_grid_high_paired = function(dd) {
    build_interval_grid_paired(dd, POLICY_INTERVAL_GRID_STEM)
  },
  policy_grid_largest_moderate = function(dd) {
    build_policy_grid_largest_stable(dd, POLICY_GRID_MODERATE_STEM)
  },
  saturation = build_saturation,
  casualty_surge = build_casualty_surge,
  casualty_surge_size = build_casualty_surge_size,
  airlift_baseline = function(dd) build_airlift(dd, "baseline"),
  airlift_interval = function(dd) build_airlift(dd, "interval"),
  airlift_reliability = function(dd) build_airlift(dd, "reliability"),
  airlift_interval_high = function(dd) build_airlift(dd, "interval", "_high_intensity"),
  airlift_reliability_high = function(dd) build_airlift(dd, "reliability", "_high_intensity"),
  forward_hold_high = function(dd) build_forward_hold(dd, "_high_intensity"),
  queue_clearance = build_queue_clearance,
  degraded_care = build_degraded_care,
  icu_gate = build_icu_gate,
  icu_gate_pathways = build_icu_gate_pathways,
  airlift_collapse = build_airlift_collapse,
  role4_census_ward = function(dd) build_role4_census(dd, "ward"),
  role4_census_origin = function(dd) build_role4_census(dd, "origin"),
  role4_operations = build_role4_operations,
  role4_tail = build_role4_tail,
  role4_backlog = build_role4_backlog,
  role4_returned = build_role4_returned,
  role4_stability = build_role4_stability,
  role4_cma = build_role4_cma,
  role4_levers_policy = function(dd) build_role4_levers(dd, "policy"),
  role4_levers_establishment = function(dd) build_role4_levers(dd, "establishment"),
  role4_levers_saturation = function(dd) build_role4_levers(dd, "saturation"),
  role4_levers_cancellation = function(dd) build_role4_levers(dd, "cancellation"),
  adequacy_matrix = build_adequacy_matrix,
  adequacy_sizing = build_adequacy_sizing,
  resolution = build_resolution,
  resolved = build_resolved,
  dow_calibration = build_dow_calibration,
  annex_generation = function(dd) build_annex(dd, "generation", ANNEX_GENERATION),
  annex_triage = function(dd) build_annex(dd, "triage", ANNEX_TRIAGE),
  annex_damage_control = function(dd) build_annex(dd, "damage_control", ANNEX_DAMAGE_CONTROL),
  annex_evacuation = function(dd) build_annex(dd, "evacuation", ANNEX_EVACUATION,
                                               ANNEX_EVACUATION_DP),
  annex_admission = function(dd) build_annex(dd, "admission", ANNEX_ADMISSION, ANNEX_ADMISSION_DP),
  annex_placement = function(dd) build_annex(dd, "placement", ANNEX_PLACEMENT, ANNEX_PLACEMENT_DP),
  annex_surgical_load = function(dd) {
    build_annex(dd, "surgical_load", ANNEX_SURGICAL_LOAD, ANNEX_SURGICAL_LOAD_DP)
  },
  annex_force = function(dd) build_annex(dd, "force", ANNEX_FORCE)
)

#' Split a markdown table row into trimmed cells
#'
#' @param line One table row.
#' @return Character vector of cells.
res_cells <- function(line) {
  trimws(strsplit(sub("\\|\\s*$", "", sub("^\\|", "", line)), "|", fixed = TRUE)[[1]])
}

#' Resolve a cell reference against the generated tables
#'
#' @param ref The reference without the `cell:` prefix: `table|row|column|part`, or the
#'   same four fields separated by `::` where the span sits inside a markdown table row,
#'   whose cells a pipe would split.
#' @param data_dir The data directory.
#' @param tables The registry of table builders to resolve the table name against.
#' @return The cell text, or its leading number (`mean`) or interval (`ci`).
res_cell_value <- function(ref, data_dir, tables = RESULTS_TABLES) {
  sep <- if (grepl("::", ref, fixed = TRUE)) "::" else "|"
  p <- strsplit(ref, sep, fixed = TRUE)[[1]]
  if (length(p) != 4L) {
    stop(sprintf("cell reference '%s' needs table%srow%scolumn%spart", ref, sep, sep, sep),
         call. = FALSE)
  }
  builder <- tables[[p[1]]]
  if (is.null(builder)) stop(sprintf("no table named '%s'", p[1]), call. = FALSE)
  lines <- builder(data_dir)
  head <- res_cells(lines[1])
  col <- match(p[3], head)
  if (is.na(col)) stop(sprintf("table '%s' has no column '%s'", p[1], p[3]), call. = FALSE)
  rows <- lapply(lines[-(1:2)], res_cells)
  hit <- Filter(function(r) identical(r[1], p[2]), rows)
  if (length(hit) != 1L) stop(sprintf("table '%s' has %d rows labelled '%s'", p[1], length(hit),
                                      p[2]), call. = FALSE)
  cell <- hit[[1]][col]
  if (p[4] %in% names(RES_PLAIN_ROUNDING)) {
    return(res_plain_figure(sub(" .*$", "", cell), p[4]))
  }
  switch(p[4],
         full = cell,
         mean = sub(" .*$", "", cell),
         ci = regmatches(cell, regexpr("\\[[^]]*\\]", cell)),
         stop(sprintf("cell part '%s' is not full, mean, ci or one of %s", p[4],
                      paste(names(RES_PLAIN_ROUNDING), collapse = ", ")), call. = FALSE))
}

#' Rounding each plain-figure cell part applies to a quoted mean
#'
#' @details The planning paper states a figure as a reader would say it, "about
#'   73" rather than "72.62", while still quoting the results paper's cell rather
#'   than typing the rounded value. `dp0` and `dp1` round to a number of decimal
#'   places; `sig1` to `sig3` to a number of significant figures. The `abs_`
#'   form of each drops the sign, so a paired difference of "−176" reads as the
#'   "176 deaths prevented" the sentence states in words.
RES_PLAIN_ROUNDING <- local({
  rules <- list(dp0 = c("dp", 0), dp1 = c("dp", 1), sig1 = c("sig", 1), sig2 = c("sig", 2),
                sig3 = c("sig", 3))
  c(rules, stats::setNames(rules, paste0("abs_", names(rules))))
})

#' A quoted mean rounded for plain prose
#'
#' @param token The leading figure of a cell, with any sign, thousands separators
#'   and unit, such as `"2,858.6"`, `"−40.43"` or `"86.8%"`.
#' @param part A name of `RES_PLAIN_ROUNDING`.
#' @return The figure rounded, its sign and unit kept and thousands separated.
#'
#' @details Stops on a token that does not open with a number, so a cell holding
#'   text cannot be quoted as a rounded figure.
res_plain_figure <- function(token, part) {
  m <- regmatches(token, regexec("^([+−-]?)([0-9][0-9,]*(\\.[0-9]+)?)(.*)$", token))[[1]]
  if (length(m) == 0L) {
    stop(sprintf("cell '%s' does not open with a number to round", token), call. = FALSE)
  }
  value <- as.numeric(gsub(",", "", m[3], fixed = TRUE))
  rule <- RES_PLAIN_ROUNDING[[part]]
  digits <- as.integer(rule[2])
  if (rule[1] == "dp") {
    value <- round(value, digits)
    dp <- digits
  } else {
    value <- signif(value, digits)
    dp <- if (value == 0) 0L else max(0L, digits - 1L - floor(log10(abs(value))))
  }
  sign <- if (startsWith(part, "abs_")) "" else m[2]
  paste0(sign, formatC(value, format = "f", digits = dp, big.mark = ","), m[5])
}

#' Content a generated span should hold
#'
#' @param name The span's name from its marker.
#' @param data_dir The data directory.
#' @param tables The registry of table builders.
#' @return A character vector of lines for a table, or a single string for a cell.
res_span_content <- function(name, data_dir, tables = RESULTS_TABLES) {
  if (startsWith(name, "cell:")) {
    return(res_cell_value(sub("^cell:", "", name), data_dir, tables))
  }
  builder <- tables[[name]]
  if (is.null(builder)) stop(sprintf("no generated table named '%s'", name), call. = FALSE)
  builder(data_dir)
}

#' Regenerate every generated span of a document
#'
#' @param text The document as one string.
#' @param data_dir The data directory.
#' @param tables The registry of table builders.
#' @return The document with each span's content replaced.
#'
#' @details A table span puts its lines on their own lines between the markers
#'   and a cell span keeps its value inline, so a sentence reads normally in
#'   the source. Rendering twice gives the same text, which is what lets a
#'   check compare a document with its own re-rendering.
render_results <- function(text, data_dir = RESULTS_DATA_DIR, tables = RESULTS_TABLES) {
  m <- gregexpr(RESULTS_SPAN_PATTERN, text, perl = TRUE)[[1]]
  if (m[1] == -1L) return(text)
  starts <- as.integer(m)
  lens <- attr(m, "match.length")
  out <- character(0)
  pos <- 1L
  for (i in seq_along(starts)) {
    span <- substr(text, starts[i], starts[i] + lens[i] - 1L)
    name <- sub(RESULTS_SPAN_PATTERN, "\\1", span, perl = TRUE)
    content <- res_span_content(name, data_dir, tables)
    block <- if (length(content) > 1L) {
      paste0("<!-- GEN ", name, " -->\n", paste(content, collapse = "\n"), "\n<!-- /GEN -->")
    } else {
      paste0("<!-- GEN ", name, " -->", content, "<!-- /GEN -->")
    }
    out <- c(out, substr(text, pos, starts[i] - 1L), block)
    pos <- starts[i] + lens[i]
  }
  paste0(paste(out, collapse = ""), substr(text, pos, nchar(text)))
}
