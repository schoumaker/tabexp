#' Compute events and exposure by years before survey or calendar years
#'
#' Computes births and person-year exposure by age group and reference
#' period. Optionally, results can be disaggregated by combinations of
#' categorical variables.
#'
#' Two types of reference periods are available:
#' - "ybs": years before survey, using each respondent's interview date.
#' - "cy": calendar years, using a common observation window based on the
#'   earliest interview date in the dataset.
#'
#' @param data A data.frame or data.table.
#' @param period Type of reference period: "ybs" or "cy". Defaults to "ybs".
#' @param period_max Maximum number of years in the observation window.
#' @param age_bins Numeric vector defining age group boundaries.
#' @param birth_vars Names of birth date variables. If NULL, variables
#'   matching the pattern b3_XX are identified automatically.
#' @param id_var Individual identifier variable.
#' @param dob_var Date of birth variable (CMC).
#' @param interview_var Interview date variable (CMC).
#' @param weight_var Sampling weight variable.
#' @param adjustment_var Adjustment factor variable. Defaults to "awfactt".
#'   Use NULL if unavailable.
#' @param weight_scale Divisor applied to sampling weights (default 1e6).
#' @param by Character vector giving the categorical variables used for
#'   disaggregation. Results are calculated for the observed combinations
#'   of their modalities. If NULL (default), no disaggregation is performed.
#'
#' @return A data.table with one row per period, age group and, when
#'   requested, combination of disaggregation variables. It contains
#'   events, exposure_py and mid_year, as well as period identifiers.
#'
#'   In calendar-year mode, the result also has a last_complete_year
#'   attribute.
#'
#' @import data.table
#' @export
tabexp <- function(data = NULL,
                   period = c("ybs", "cy"),
                   period_max = 40,
                   age_bins = seq(10, 50, by = 5),
                   birth_vars = NULL,
                   id_var = "caseid",
                   dob_var = "v011",
                   interview_var = "v008",
                   weight_var = "v005",
                   adjustment_var = "awfactt",
                   weight_scale = 1e6,
                   by = NULL) {

  # --- Options and validation ----------------------------------------

  period <- match.arg(period)
  period_type <- period

  if (length(period_max) != 1 ||
      !is.numeric(period_max) ||
      !is.finite(period_max) ||
      period_max <= 0 ||
      period_max != floor(period_max)) {
    stop("`period_max` must be a positive integer.")
  }

  if (length(weight_scale) != 1 ||
      !is.numeric(weight_scale) ||
      !is.finite(weight_scale) ||
      weight_scale <= 0) {
    stop("`weight_scale` must be a positive numeric value.")
  }

  if (length(age_bins) < 2 ||
      !is.numeric(age_bins) ||
      any(!is.finite(age_bins)) ||
      is.unsorted(age_bins, strictly = TRUE)) {
    stop("`age_bins` must contain at least two strictly increasing numeric values.")
  }

  if (!is.null(by)) {
    if (!is.character(by) || length(by) == 0 ||
        anyNA(by) || any(!nzchar(by))) {
      stop("`by` must be NULL or a character vector of variable names.")
    }

    if (anyDuplicated(by)) {
      stop("Variables in `by` must be unique.")
    }
  }

  by_vars <- by

  # These names are used internally by tabexp and cannot safely be used
  # as disaggregation variables.
  reserved_by_vars <- c(
    "caseid", "v011", "v008", "weight", "awfactt",
    "start", "end", "start_cmc", "end_cmc",
    "birth_order", "birth_cmc",
    "period", "age_group", "births", "events",
    "exposure_py", "mid_year", "period_type",
    "ybs", "cy", "duration", "py"
  )

  if (length(by_vars) > 0 &&
      any(by_vars %in% reserved_by_vars)) {
    stop(
      "The following variables in `by` conflict with internal tabexp ",
      "variables: ",
      paste(intersect(by_vars, reserved_by_vars), collapse = ", "),
      ". Please rename these variables or use their original DHS names."
    )
  }

  # --- Check variables and retain only those needed ------------------

  data_names <- names(data)

  required_vars <- c(
    id_var,
    dob_var,
    interview_var,
    weight_var
  )

  missing_vars <- setdiff(required_vars, data_names)

  if (length(missing_vars) > 0) {
    stop(
      "Missing required variables: ",
      paste(missing_vars, collapse = ", ")
    )
  }

  missing_by_vars <- setdiff(by_vars, data_names)

  if (length(missing_by_vars) > 0) {
    stop(
      "Missing variables in `by`: ",
      paste(missing_by_vars, collapse = ", ")
    )
  }

  # Identify birth variables before subsetting the input data.
  if (is.null(birth_vars)) {
    birth_vars <- grep(
      "^b3_[0-9]{2}$",
      data_names,
      value = TRUE
    )
  }

  missing_birth_vars <- setdiff(birth_vars, data_names)

  if (length(missing_birth_vars) > 0) {
    stop(
      "Missing birth variables: ",
      paste(missing_birth_vars, collapse = ", ")
    )
  }

  if (length(birth_vars) == 0) {
    stop("No birth history variables found.")
  }

  # Keep only variables used by the calculation. The adjustment factor
  # is optional: when absent, the function creates awfactt = 100.
  needed_vars <- unique(c(
    required_vars,
    if (!is.null(adjustment_var) && adjustment_var %in% data_names) {
      adjustment_var
    },
    birth_vars,
    by_vars
  ))

  raw <- data.table::copy(
    data.table::as.data.table(data)[, needed_vars, with = FALSE]
  )


  # --- Standardize variable names internally -------------------------

  raw[, caseid := get(id_var)]

  raw[, v011 := as.numeric(
    haven::zap_labels(get(dob_var))
  )]

  raw[, v008 := as.numeric(
    haven::zap_labels(get(interview_var))
  )]

  raw[, weight :=
        as.numeric(haven::zap_labels(get(weight_var))) /
        weight_scale]

  # Calculate the mean interview date before excluding missing
  # disaggregation values. This keeps the ybs midpoint calculation
  # independent of the selected disaggregation variables.
  if (period == "ybs") {
    mean_v008 <- mean(raw$v008, na.rm = TRUE)
  }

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


  # --- Define calendar-year reference window -------------------------

  if (period == "cy") {

    min_interview <- min(raw$v008, na.rm = TRUE)

    if (!is.finite(min_interview)) {
      stop("No valid interview dates found.")
    }

    # Year of the earliest interview
    first_interview_year <-
      floor((min_interview - 1) / 12) + 1900

    # Last calendar year fully observed for everybody
    last_complete_year <- first_interview_year - 1

    # First calendar year in the observation window
    first_calendar_year <-
      last_complete_year - period_max + 1

    # CMC corresponding to January 1
    calendar_start <-
      (first_calendar_year - 1900) * 12 + 1

    # Exclusive end: January 1 following the last complete year
    calendar_end <-
      (last_complete_year + 1 - 1900) * 12 + 1

  }


  # --- Handle missing disaggregation values --------------------------

  # A respondent is excluded if at least one requested disaggregation
  # variable is missing. With by = NULL, the original sample is retained.
  if (length(by_vars) > 0) {
    raw <- raw[
      stats::complete.cases(raw[, by_vars, with = FALSE])
    ]
  }


  # --- Create exposure intervals -------------------------------------

  if (period == "ybs") {

    # Years before survey
    # Original interval construction, with disaggregation variables
    # carried along unchanged.

    split_periods <- raw[, {

      age_at_interview <- v008 - v011

      max_months <- min(
        age_at_interview,
        period_max * 12
      )

      # Beginning of the observation period
      period_start <- v008 - max_months

      # Annual cutpoints
      year_cutpoints <- if (max_months >= 12) {
        v008 - seq(12, max_months, by = 12)
      } else {
        numeric(0)
      }

      # Five-year age cutpoints
      age_cutpoints <- v011 +
        seq(0, age_at_interview, by = 60)

      # Combine cutpoints
      cutpoints <- sort(unique(c(
        period_start,
        year_cutpoints,
        age_cutpoints
      )))

      cutpoints <- cutpoints[
        cutpoints >= period_start &
          cutpoints < v008
      ]

      start_cmc <- cutpoints

      end_cmc <- c(
        cutpoints[-1] - 1,
        v008 - 1
      )

      by_values <- if (length(by_vars) > 0) {
        lapply(by_vars, function(v) .SD[[v]][1L])
      } else {
        list()
      }
      names(by_values) <- by_vars

      c(
        list(
          start_cmc = start_cmc,
          end_cmc = end_cmc,

          period = as.integer(
            floor((v008 - start_cmc - 1) / 12)
          ),

          age_group = cut(
            (start_cmc - v011) / 12,
            breaks = age_bins,
            right = FALSE
          ),

          weight = weight,
          v011 = v011,
          v008 = v008,
          awfactt = awfactt
        ),
        by_values
      )

    }, by = caseid]

  } else {

    # Calendar years
    # Each respondent is observed between:
    # - January 1 of the first calendar year or date of birth
    # - January 1 after the last complete year or interview date

    raw_cy <- raw[
      is.finite(v011) &
        is.finite(v008) &
        v008 > calendar_start &
        v011 < pmin(calendar_end, v008)
    ]

    split_periods <- raw_cy[, {

      # Start of individual observation
      period_start <- max(
        calendar_start,
        v011
      )

      # End of individual observation (exclusive)
      period_end <- min(
        calendar_end,
        v008
      )

      # Calendar-year cutpoints (January 1)
      year_cutpoints <- if (period_end - period_start > 12) {
        seq(
          ceiling((period_start - 1) / 12) * 12 + 1,
          period_end - 1,
          by = 12
        )
      } else {
        numeric(0)
      }

      # Age-group boundaries
      age_cutpoints <- v011 + age_bins * 12

      # Combine cutpoints
      cutpoints <- sort(unique(c(
        period_start,
        year_cutpoints,
        age_cutpoints
      )))

      cutpoints <- cutpoints[
        cutpoints >= period_start &
          cutpoints < period_end
      ]

      start_cmc <- cutpoints

      end_cmc <- c(
        cutpoints[-1] - 1,
        period_end - 1
      )

      by_values <- if (length(by_vars) > 0) {
        lapply(by_vars, function(v) .SD[[v]][1L])
      } else {
        list()
      }
      names(by_values) <- by_vars

      c(
        list(
          start_cmc = start_cmc,
          end_cmc = end_cmc,

          period = as.integer(
            floor((start_cmc - 1) / 12) + 1900
          ),

          age_group = cut(
            (start_cmc - v011) / 12,
            breaks = age_bins,
            right = FALSE
          ),

          weight = weight,
          v011 = v011,
          v008 = v008,
          awfactt = awfactt
        ),
        by_values
      )

    }, by = caseid]

  }


  # --- Birth histories -----------------------------------------------

  births_long <- data.table::melt(
    raw[, c("caseid", birth_vars), with = FALSE],
    id.vars = "caseid",
    measure.vars = birth_vars,
    variable.name = "birth_order",
    value.name = "birth_cmc",
    na.rm = TRUE
  )

  # Ensure numeric type, including when all birth dates are missing
  births_long[, birth_cmc := as.numeric(
    haven::zap_labels(birth_cmc)
  )]

  births_long[, `:=`(
    start = as.numeric(birth_cmc),
    end = as.numeric(birth_cmc)
  )]


  # --- Match births to intervals -------------------------------------

  interval_cols <- c(
    "caseid",
    "start_cmc",
    "end_cmc",
    "age_group",
    "period",
    by_vars
  )

  intervals <- split_periods[, ..interval_cols]

  data.table::setnames(
    intervals,
    c("start_cmc", "end_cmc"),
    c("start", "end")
  )

  data.table::setkey(
    intervals,
    caseid,
    start,
    end
  )

  data.table::setkey(
    births_long,
    caseid,
    start,
    end
  )

  events <- data.table::foverlaps(
    births_long,
    intervals,
    nomatch = 0
  )


  # Count births by interval and disaggregation combination
  birth_group_vars <- c(
    "caseid",
    "start",
    "age_group",
    "period",
    by_vars
  )

  birth_counts <- events[
    ,
    .(births = .N),
    by = birth_group_vars
  ]

  data.table::setnames(
    birth_counts,
    "start",
    "start_cmc"
  )

  # Merge birth counts with exposure intervals
  merge_vars <- c(
    "caseid",
    "start_cmc",
    "age_group",
    "period",
    by_vars
  )

  split_periods <- merge(
    split_periods,
    birth_counts,
    by = merge_vars,
    all.x = TRUE
  )

  split_periods[
    is.na(births),
    births := 0
  ]


  # --- Exposure and weighted events ----------------------------------

  split_periods[, duration :=
                  (end_cmc - start_cmc + 1) / 12]

  split_periods[
    is.na(awfactt),
    awfactt := 100
  ]

  split_periods[, py :=
                  duration * weight * awfactt / 100]

  split_periods[, events :=
                  births * weight]

  split_periods <- split_periods[
    !is.na(age_group)
  ]


  # --- Aggregate -----------------------------------------------------

  agg_vars <- c(
    "period",
    "age_group",
    by_vars
  )

  agg_table <- split_periods[
    ,
    .(
      births = sum(births, na.rm = TRUE),
      events = sum(events, na.rm = TRUE),
      exposure_py = sum(py, na.rm = TRUE)
    ),
    by = agg_vars
  ]

  data.table::setorderv(
    agg_table,
    c("period", "age_group", by_vars)
  )


  # --- Mid-year ------------------------------------------------------

  if (period_type == "ybs") {

    agg_table[, mid_year :=
                round(
                  1900 +
                    (mean_v008 - (period * 12 + 6)) / 12,
                  1
                )]

  } else {

    # Midpoint of each calendar year
    agg_table[, mid_year := period + 0.5]

  }

  # --- Period type and time variables -------------------------------

  agg_table[, period_type := period_type]

  if (period_type == "ybs") {

    agg_table[, ybs := as.integer(period)]
    agg_table[, cy := NA_integer_]

  } else {

    agg_table[, ybs := NA_integer_]
    agg_table[, cy := as.integer(period)]

  }

  # --- Final result --------------------------------------------------

  result_vars <- c(
    "period",
    "period_type",
    "ybs",
    "cy",
    "age_group",
    by_vars,
    "events",
    "exposure_py",
    "mid_year"
  )

  result <- agg_table[
    ,
    ..result_vars
  ]

  result <- haven::zap_labels(result)

  # Store the last complete calendar year as an attribute
  if (period_type == "cy") {
    attr(result, "last_complete_year") <- last_complete_year
  }


  result
}
