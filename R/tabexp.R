#' Author : bruno.schoumaker-uclouvain.be
#' Compute events and exposure by years before survey (YBS)
#'
#' Computes births and person-year exposure by age group
#' and years before survey using person-period intervals.
#'
#' @import data.table
#' @param data A data.frame or data.table.
#' @param ybs_max Maximum years before survey.
#' @param age_bins Age group breaks.
#' @param birth_vars Names of birth date variables.
#' @param id_var Individual identifier variable.
#' @param dob_var Date of birth variable (CMC).
#' @param interview_var Interview date variable (CMC).
#' @param weight_var Sampling weight variable.
#' @param adjustment_var Adjustment factor variable.
#'   Use NULL if unavailable.
#' @param weight_scale Divisor applied to sampling weights.
#'   Defaults to 1e6 (DHS convention).
#'
#' @return A data.table with YBS, age_group, events,
#'   exposure_py and mid_year.
#'
#' @export

tabexp <- function(data = NULL,
                   ybs_max = 40,
                   age_bins = seq(10, 50, by = 5),
                   birth_vars = NULL,
                   id_var = "caseid",
                   dob_var = "v011",
                   interview_var = "v008",
                   weight_var = "v005",
                   adjustment_var = "awfactt",
                   weight_scale = 1e6) {

  # --- Load and copy data --------------------------------------------

  raw <- data.table::copy(data.table::as.data.table(data))

  # --- Check variables -----------------------------------------------

  required_vars <- c(id_var, dob_var, interview_var, weight_var)

  missing_vars <- setdiff(required_vars, names(raw))

  if (length(missing_vars) > 0) {
    stop("Missing required variables: ",
         paste(missing_vars, collapse = ", "))
  }

  if (length(weight_scale) != 1 ||
      !is.numeric(weight_scale) ||
      !is.finite(weight_scale) ||
      weight_scale <= 0) {
    stop("`weight_scale` must be a positive numeric value.")
  }

  # --- Identify birth variables --------------------------------------

  if (is.null(birth_vars)) {
    birth_vars <- grep("^b3_[0-9]{2}$", names(raw), value = TRUE)
  }

  missing_birth_vars <- setdiff(birth_vars, names(raw))

  if (length(missing_birth_vars) > 0) {
    stop("Missing birth variables: ",
         paste(missing_birth_vars, collapse = ", "))
  }

  if (length(birth_vars) == 0) {
    stop("No birth history variables found.")
  }

  # --- Standardize variable names internally -------------------------

  raw[, caseid := get(id_var)]
  raw[, v011 := as.numeric(haven::zap_labels(get(dob_var)))]
  raw[, v008 := as.numeric(haven::zap_labels(get(interview_var)))]

  raw[, weight := as.numeric(haven::zap_labels(get(weight_var))) /
        weight_scale]


  # --- Adjustment factor ---------------------------------------------

  if (is.null(adjustment_var)) {

    raw[, awfactt := 100]

  } else if (adjustment_var %in% names(raw)) {

    raw[, awfactt := as.numeric(
      haven::zap_labels(get(adjustment_var))
    )]

  } else {

    raw[, awfactt := 100]

  }


  # --- Create exposure intervals -------------------------------------

  split_periods <- raw[, {

    age_at_interview <- v008 - v011
    max_months <- min(age_at_interview, ybs_max * 12)

    # Beginning of the observation period
    period_start <- v008 - max_months

    # Annual cutpoints
    year_cutpoints <- if (max_months >= 12) {
      v008 - seq(12, max_months, by = 12)
    } else {
      numeric(0)
    }

    # Five-year age cutpoints
    age_cutpoints <- v011 + seq(0, age_at_interview, by = 60)

    # Combine cutpoints and enforce the YBS limit
    cutpoints <- sort(unique(c(
      period_start,
      year_cutpoints,
      age_cutpoints
    )))

    cutpoints <- cutpoints[
      cutpoints >= period_start & cutpoints < v008
    ]

    start_cmc <- cutpoints
    end_cmc <- c(cutpoints[-1] - 1, v008 - 1)

    .(
      start_cmc = start_cmc,
      end_cmc = end_cmc,
      age = floor((start_cmc - v011) / 12),
      YBS = floor((v008 - start_cmc - 1) / 12),
      age_group = cut(
        (start_cmc - v011) / 12,
        breaks = age_bins,
        right = FALSE
      ),
      weight = weight,
      v011 = v011,
      v008 = v008,
      awfactt = awfactt
    )

  }, by = caseid]



  # --- Birth histories -----------------------------------------------

  births_long <- data.table::melt(
    raw[, c("caseid", birth_vars), with = FALSE],
    id.vars = "caseid",
    measure.vars = birth_vars,
    variable.name = "birth_order",
    value.name = "birth_cmc",
    na.rm = TRUE
  )

  births_long[, `:=`(
    start = birth_cmc,
    end = birth_cmc
  )]

  # --- Match births to intervals -------------------------------------

  intervals <- split_periods[
    ,
    .(
      caseid,
      start = start_cmc,
      end = end_cmc,
      age_group,
      YBS
    )
  ]

  data.table::setkey(intervals, caseid, start, end)

  data.table::setkey(births_long, caseid, start, end)

  events <- data.table::foverlaps(
    births_long,
    intervals,
    nomatch = 0
  )

  # Count births by interval
  birth_counts <- events[
    ,
    .(births = .N),
    by = .(caseid, start, age_group, YBS)
  ]

  data.table::setnames(birth_counts, "start", "start_cmc")

  # Merge birth counts with exposure intervals
  split_periods <- merge(
    split_periods,
    birth_counts,
    by = c("caseid", "start_cmc", "age_group", "YBS"),
    all.x = TRUE
  )

  split_periods[is.na(births), births := 0]

  # --- Exposure and weighted events ----------------------------------

  split_periods[, duration :=
                  (end_cmc - start_cmc + 1) / 12]

  split_periods[is.na(awfactt), awfactt := 100]

  split_periods[, py :=
                  duration * weight * awfactt / 100]

  split_periods[, events := births * weight]

  split_periods <- split_periods[!is.na(age_group)]

  # --- Aggregate -----------------------------------------------------

  agg_table <- split_periods[
    ,
    .(
      births = sum(births, na.rm = TRUE),
      events = sum(events, na.rm = TRUE),
      exposure_py = sum(py, na.rm = TRUE)
    ),
    by = .(YBS, age_group)
  ][order(YBS, age_group)]

  # --- Mid-year ------------------------------------------------------

  mean_v008 <- mean(raw$v008, na.rm = TRUE)

  agg_table[, mid_cmc :=
              mean_v008 - (YBS * 12 + 6)]

  agg_table[, mid_year :=
              round(1900 + mid_cmc / 12, 1)]

  # --- Final result --------------------------------------------------

  result <- agg_table[
    ,
    .(
      YBS,
      age_group,
      events,
      exposure_py,
      mid_year
    )
  ]

  haven::zap_labels(result)
}
