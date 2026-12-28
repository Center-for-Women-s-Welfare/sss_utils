#' Parse and Validate Inflation Target Month
#'
#' Parses a config value like `"2026-04"` into components used by inflation
#' calculations and enforces allowed target months.
#'
#' @param inflation_target Character scalar in `"YYYY-MM"` format.
#' @param allowed_months Integer vector of allowed months. Defaults to January
#'   and April (`c(1L, 4L)`).
#'
#' @return A named list with:
#' \describe{
#'   \item{year}{Integer year, e.g. `2026L`}
#'   \item{month}{Integer month, e.g. `4L`}
#'   \item{month_abb}{Three-letter month abbreviation used by CPI data, e.g. `"Apr"`}
#'   \item{month_full}{Full month name, e.g. `"April"`}
#'   \item{label}{Display label, e.g. `"Apr 2026"`}
#'   \item{iso}{Normalized `"YYYY-MM"` string}
#'   \item{key}{Sortable integer key `year * 100 + month`, e.g. `202604L`}
#' }
#'
#' @examples
#' parse_inflation_target("2026-01")
#' parse_inflation_target("2026-04")
#'
#' @export
parse_inflation_target <- function(inflation_target, allowed_months = c(1L, 4L)) {
  # ---- basic type/length checks ----
  if (!is.character(inflation_target) || length(inflation_target) != 1L || is.na(inflation_target)) {
    stop(
      "`inflation_target` must be a single non-missing character string in 'YYYY-MM' format.",
      call. = FALSE
    )
  }

  inflation_target <- trimws(inflation_target)

  # ---- strict format check ----
  # Accept only exactly YYYY-MM where MM is 01..12.
  m <- regexec("^([0-9]{4})-(0[1-9]|1[0-2])$", inflation_target)
  parts <- regmatches(inflation_target, m)[[1]]

  if (length(parts) == 0L) {
    stop(
      "Invalid `inflation_target` format: '", inflation_target,
      "'. Expected 'YYYY-MM' (example: '2026-04').",
      call. = FALSE
    )
  }

  year  <- as.integer(parts[2])
  month <- as.integer(parts[3])

  # ---- allowed month check (policy) ----
  allowed_months <- as.integer(allowed_months)
  if (length(allowed_months) == 0L || any(is.na(allowed_months))) {
    stop("`allowed_months` must contain at least one valid month integer.", call. = FALSE)
  }
  if (any(allowed_months < 1L | allowed_months > 12L)) {
    stop("`allowed_months` values must be between 1 and 12.", call. = FALSE)
  }

  if (!month %in% allowed_months) {
    allowed_fmt <- sprintf("%02d", sort(unique(allowed_months)))
    stop(
      "Month '", sprintf("%02d", month), "' in `inflation_target` is not allowed. ",
      "Allowed months are: ", paste(allowed_fmt, collapse = ", "),
      ".",
      call. = FALSE
    )
  }

  # ---- labels used elsewhere in inflation logic/logging ----
  month_abb  <- month.abb[month]   # Jan, Feb, ... (matches inflation columns)
  month_full <- month.name[month]  # January, February, ...
  iso        <- sprintf("%04d-%02d", year, month)
  label      <- sprintf("%s %d", month_abb, year)
  key        <- as.integer(year * 100L + month)

  list(
    year = year,
    month = month,
    month_abb = month_abb,
    month_full = month_full,
    label = label,
    iso = iso,
    key = key
  )
}

# Signal a classed error so callers can catch specific failure modes
sss_abort <- function(message, class) {
  stop(structure(
    class = c(class, "sss_error", "error", "condition"),
    list(message = message, call = NULL)
  ))
}

# Interactive confirmation of a fallback month for one CPI series.
# `available_months` needs columns: year, period, period_num, key.
# Returns the chosen row of `available_months`.
prompt_inflation_fallback <- function(data_point_name,
                                      requested_label,
                                      proposed,
                                      available_months,
                                      prompt_fn = readline) {
  fmt_ym <- function(y, m) sprintf("%04d-%02d", as.integer(y), as.integer(m))
  proposed_ym <- fmt_ym(proposed$year, proposed$period_num)

  repeat {
    ans <- tolower(trimws(prompt_fn(sprintf(
      "No inflation data for %s (requested %s). Accept fallback to %s? [Y/n]: ",
      data_point_name, requested_label, proposed_ym
    ))))
    if (ans %in% c("", "y", "yes")) return(proposed)
    if (ans %in% c("n", "no")) break
    message("Please answer Y or N.")
  }

  first <- available_months[1, ]
  last  <- available_months[nrow(available_months), ]
  range_txt <- sprintf("%s to %s",
                       fmt_ym(first$year, first$period_num),
                       fmt_ym(last$year, last$period_num))

  repeat {
    ym <- trimws(prompt_fn(sprintf(
      "Enter fallback month for %s as YYYY-MM (available %s, 'q' to abort): ",
      data_point_name, range_txt
    )))
    if (tolower(ym) %in% c("q", "quit")) {
      sss_abort("Inflation fallback selection aborted by user.",
                "sss_inflation_fallback_aborted")
    }
    if (!grepl("^[0-9]{4}-(0[1-9]|1[0-2])$", ym)) {
      message("Format must be YYYY-MM (example: 2026-01).")
      next
    }
    key <- as.integer(substr(ym, 1, 4)) * 100L + as.integer(substr(ym, 6, 7))
    hit <- available_months[available_months$key == key, ]
    if (nrow(hit) == 1) return(hit)
    message("No CPI data for ", ym, " in this series.")
  }
}

#' Get an Inflation Factor for a Specific Cost Category
#'
#' Calculates a target-month index divided by a category-specific base index.
#'
#' @param data_point_name Dataset name in metadata.
#' @param inflation_df Normalized BLS data with `series_id`, `year`, `period`,
#'   and numeric `value` columns. Monthly observations use M01–M12; annual
#'   averages use M13.
#' @param meta_df Metadata with `dataset_name`, `series_id`, and `effective_date`.
#' @param child_care_inflation_df Child-care base month and year by state.
#' @param state_name State name, required for child care.
#' @param target Parsed target from [parse_inflation_target()].
#' @param on_missing_target What to do when CPI for the requested target month
#'   is unavailable for a series. One of:
#'   \itemize{
#'     \item `"ask"` (default): interactively propose the nearest earlier
#'       available month and let the user accept it or enter another month.
#'       Errors if the session is not interactive.
#'     \item `"latest"`: warn and use the nearest earlier available month.
#'     \item `"error"`: stop.
#'   }
#' @param prompt_fn Function used to read user input for interactive fallback
#'   selection (default [readline()]);
#'   mainly useful for testing.
#'
#' @return A numeric factor with attributes identifying its base and target:
#' \describe{
#'   \item{requested_target}{e.g., "Apr 2026"}
#'   \item{used_target}{e.g., "Jan 2026" (if fallback occurred)}
#'   \item{used_target_key}{integer key YYYYMM}
#'   \item{latest_available_target}{latest available month label for the series}
#'   \item{fell_back}{TRUE/FALSE}
#'   \item{series_id}{CPI series used}
#'   \item{base_period}{base period ("Annual" or month abbreviation)}
#'   \item{base_year}{base year}
#' }
#'
#' @export
get_inflation_factor <- function(data_point_name,
                                 inflation_df,
                                 meta_df,
                                 child_care_inflation_df = NULL,
                                 state_name = NULL,
                                 target,
                                 on_missing_target = c("ask", "latest", "error"),
                                 prompt_fn = readline) {
  on_missing_target <- match.arg(on_missing_target)
  
  # ---- validate target ----
  target_fields <- c("year", "month", "month_abb", "label", "iso", "key")
  if (!is.list(target) || !all(target_fields %in% names(target))) {
    stop("`target` must be the output of parse_inflation_target().",
         call. = FALSE)
  }
  
  required_columns <- c("series_id", "year", "period", "value")
  if (!all(required_columns %in% names(inflation_df))) {
    stop("`inflation_df` must contain: ",
         paste(required_columns, collapse = ", "), ".", call. = FALSE)
  }
  if (!is.numeric(inflation_df$value)) {
    stop("`inflation_df$value` must be numeric.", call. = FALSE)
  }
  if (!all(c("dataset_name", "series_id", "effective_date") %in% names(meta_df))) {
    stop("`meta_df` is missing required columns.", call. = FALSE)
  }
  
  # --- Look up metadata ---
  meta_row <- meta_df[!is.na(meta_df$dataset_name) &
                        meta_df$dataset_name == data_point_name, , drop = FALSE]
  if (nrow(meta_row) != 1L) {
    stop("Expected exactly one metadata row for '", data_point_name,
         "'; found ", nrow(meta_row), ".", call. = FALSE)
  }
  
  series_id_val <- as.character(meta_row$series_id[[1]])
  if (is.na(series_id_val) || !nzchar(trimws(series_id_val))) {
    stop("Missing series ID for '", data_point_name, "'.", call. = FALSE)
  }
  
  series_data <- inflation_df[
    !is.na(inflation_df$series_id) &
      inflation_df$series_id == series_id_val,
    required_columns,
    drop = FALSE
  ]
  if (nrow(series_data) == 0L) {
    stop("No data found for series ", series_id_val, ".", call. = FALSE)
  }
  
  year_num <- suppressWarnings(as.numeric(as.character(series_data$year)))
  if (anyNA(year_num) || any(!is.finite(year_num)) ||
      any(year_num != floor(year_num))) {
    stop("Invalid year in series ", series_id_val, ".", call. = FALSE)
  }
  series_data$year <- year_num
  series_data$period <- as.character(series_data$period)
  if (anyNA(series_data$period) || any(!nzchar(series_data$period))) {
    stop("Missing period in series ", series_id_val, ".", call. = FALSE)
  }
  if (anyDuplicated(series_data[c("series_id", "year", "period")])) {
    stop("Duplicate observations in series ", series_id_val, ".", call. = FALSE)
  }
  
  # This function targets months, not quarters or half-year averages.
  if (!any(grepl("^M(0[1-9]|1[0-2])$", series_data$period))) {
    stop("Series ", series_id_val,
         " has no monthly observations; use a monthly series.", call. = FALSE)
  }
  
  # ---- Determine base CPI period ----
  if (data_point_name != "child care") {
    base_year_raw <- meta_row$effective_date[[1]]
    base_period <- "Annual"
    base_code <- "M13"
  } else {
    if (is.null(child_care_inflation_df) || is.null(state_name)) {
      stop("Child care requires `child_care_inflation_df` and `state_name`.",
           call. = FALSE)
    }
    child_columns <- c("state_name", "base_cpi_year", "base_cpi_month")
    if (!all(child_columns %in% names(child_care_inflation_df))) {
      stop("`child_care_inflation_df` is missing required columns.", call. = FALSE)
    }
    
    child_rows <- child_care_inflation_df[
      !is.na(child_care_inflation_df$state_name) &
        tolower(child_care_inflation_df$state_name) == tolower(state_name),
      ,
      drop = FALSE
    ]
    if (nrow(child_rows) == 0L) {
      sss_abort(
        paste0("No child care base row for state: ", state_name),
        "sss_child_care_base_missing"
      )
    }
    if (nrow(child_rows) != 1L) {
      stop("Expected one child care base row for ", state_name, ".",
           call. = FALSE)
    }
    
    base_year_raw <- child_rows$base_cpi_year[[1]]
    base_month_raw <- as.character(child_rows$base_cpi_month[[1]])
    if (is.na(base_year_raw) || !nzchar(trimws(as.character(base_year_raw))) ||
        is.na(base_month_raw) || !nzchar(trimws(base_month_raw))) {
      sss_abort(
        paste0("Missing child care base year/month for state: ", state_name),
        "sss_child_care_base_missing"
      )
    }
    
    base_month_text <- tolower(trimws(base_month_raw))
    if (base_month_text == "sept") base_month_text <- "sep"
    base_month <- match(base_month_text, tolower(month.name))
    if (is.na(base_month)) {
      base_month <- match(base_month_text, tolower(month.abb))
    }
    if (is.na(base_month)) {
      stop("Invalid child care base month for ", state_name, ".", call. = FALSE)
    }
    base_period <- month.abb[base_month]
    base_code <- sprintf("M%02d", base_month)
  }
  
  base_year <- suppressWarnings(as.numeric(as.character(base_year_raw)))
  if (length(base_year) != 1L || is.na(base_year) ||
      !is.finite(base_year) || base_year != floor(base_year)) {
    stop("Invalid base year for '", data_point_name, "'.", call. = FALSE)
  }
  base_year <- as.integer(base_year)
  
  base_row <- series_data[
    series_data$year == base_year & series_data$period == base_code,
    ,
    drop = FALSE
  ]
  if (nrow(base_row) != 1L || is.na(base_row$value[[1]]) ||
      !is.finite(base_row$value[[1]]) || base_row$value[[1]] <= 0) {
    stop("Valid base index not found for '", data_point_name,
         "' (series ", series_id_val, ", ", base_period, " ", base_year, ").",
         call. = FALSE)
  }
  
  # ----  Get base CPI ----
  base_cpi <- base_row$value[[1]]
  
  # --- Collect available monthly CPI for targeting ---
  monthly <- grepl("^M(0[1-9]|1[0-2])$", series_data$period)
  available_months <- series_data[
    monthly & !is.na(series_data$value) &
      is.finite(series_data$value) & series_data$value > 0,
    ,
    drop = FALSE
  ]
  if (nrow(available_months) == 0L) {
    stop("No valid monthly observations for series ", series_id_val, ".",
         call. = FALSE)
  }
  
  available_months$period_num <- as.integer(
    substring(available_months$period, 2L)
  )
  available_months$period <- month.abb[available_months$period_num]
  available_months$key <- as.integer(
    available_months$year * 100L + available_months$period_num
  )
  available_months <- available_months[
    order(available_months$key), , drop = FALSE
  ]
  
  latest_row <- available_months[nrow(available_months), , drop = FALSE]
  latest_label <- sprintf("%s %d", latest_row$period, latest_row$year)
  
  # --- Choose target row ---
  target_row <- available_months[
    available_months$key == target$key, , drop = FALSE
  ]
  fell_back <- FALSE
  
  if (nrow(target_row) == 0L) {
    prior <- available_months[
      available_months$key < target$key, , drop = FALSE
    ]
    if (nrow(prior) == 0L) {
      sss_abort(
        paste0("No index data at or before ", target$label,
               " for '", data_point_name, "' (series ", series_id_val, ")."),
        "sss_inflation_target_unavailable"
      )
    }
    
    proposed <- prior[nrow(prior), , drop = FALSE]
    proposed_label <- sprintf("%s %d", proposed$period, proposed$year)
    
    if (on_missing_target == "error") {
      sss_abort(
        paste0("No index data for ", target$label, " for '", data_point_name,
               "' (series ", series_id_val, "; latest available: ",
               latest_label, ")."),
        "sss_inflation_target_unavailable"
      )
    } else if (on_missing_target == "latest") {
      warning("No index data for '", data_point_name, "' at ", target$label,
              ". Falling back to ", proposed_label, ".", call. = FALSE)
      target_row <- proposed
    } else {
      if (!interactive() && identical(prompt_fn, readline)) {
        sss_abort(
          "Cannot prompt for a fallback in a non-interactive session.",
          "sss_inflation_target_unavailable"
        )
      }
      target_row <- prompt_inflation_fallback(
        data_point_name, target$label, proposed, available_months, prompt_fn
      )
      message("Using ", sprintf("%s %d", target_row$period, target_row$year),
              " for '", data_point_name, "'.")
    }
    fell_back <- TRUE
  }
  
  target_cpi <- target_row$value[[1]]
  
  # --- Calculate and return inflation factor ---
  inflation_factor <- target_cpi / base_cpi
  # optional sanity warning retained
  if (inflation_factor <= 1) {
    warning("Inflation factor for '", data_point_name, "' is ",
            signif(inflation_factor, 6),
            " (<= 1), indicating deflation or no change. Verify source data.",
            call. = FALSE)
  }
  
  # attach metadata for logging/auditing
  attr(inflation_factor, "requested_target") <- target$label
  attr(inflation_factor, "used_target") <- sprintf(
    "%s %d", target_row$period[[1]], target_row$year[[1]]
  )
  attr(inflation_factor, "used_target_key") <- as.integer(target_row$key[[1]])
  attr(inflation_factor, "latest_available_target") <- latest_label
  attr(inflation_factor, "fell_back") <- fell_back
  attr(inflation_factor, "series_id") <- series_id_val
  attr(inflation_factor, "base_period") <- base_period
  attr(inflation_factor, "base_year") <- base_year
  attr(inflation_factor, "base_cpi") <- base_cpi
  attr(inflation_factor, "target_cpi") <- target_cpi
  
  inflation_factor
}

#' Get All Inflation Factors for a Given State
#'
#' Computes inflation factors for every cost category used in Self-Sufficiency
#' Standard (SSS) calculations, inflating from each category's base CPI to the
#' target month/year set in the config (see [parse_inflation_target()]).
#'
#' @details
#' Factors are computed for `transportation_fixed`, `transportation_insurance`,
#' `health_oop`, `health_premium` and `child care`. Each category is evaluated
#' against its own CPI series, so availability of the target month can differ
#' by category.
#'
#' **Missing target month.** If CPI is unavailable for the target month in a
#' category's series, behavior is controlled by `on_missing_target`. In the
#' default `"ask"` mode the user is prompted per category to accept the
#' proposed fallback month (the nearest earlier month with data) or enter a
#' different `YYYY-MM`. See [get_inflation_factor()].
#'
#' **Child care defaults.** The child care factor is set to `1.0` (with a
#' warning and a `defaulted` attribute) only when the state's child care base
#' inputs are missing from `child_care_inflation_df` (no row for the state, or
#' no base year/month). All other problems, such as missing base CPI,
#' duplicate rows, unavailable target month or an aborted prompt, are raised as
#' errors.
#'
#' @param state_name Full state name (e.g., `"Alabama"`).
#' @param inflation_df BLS CPI values in wide format with a `Series ID` column
#'   and one column per `"Mon YYYY"` / `"Annual YYYY"` period.
#' @param meta_df Metadata with `dataset_name`, `series_id` and `effective_date`.
#' @param child_care_inflation_df Data frame with `state_name`, `base_cpi_year`
#'   and `base_cpi_month` for child care.
#' @param target Parsed target list from [parse_inflation_target()].
#' @param on_missing_target One of `"ask"` (default), `"latest"` or `"error"`.
#'   See [get_inflation_factor()].
#' @param prompt_fn Function used to read user input (default [readline()]).
#'
#' @return A named list of numeric inflation factors with names
#'   `transportation_fixed`, `transportation_insurance`, `health_oop`,
#'   `health_premium` and `child care`. Each element carries attributes for
#'   logging: `requested_target`, `used_target`, `used_target_key`,
#'   `latest_available_target`, `fell_back`, `series_id`, `base_period` and
#'   `base_year`. A defaulted child care factor instead carries
#'   `defaulted = TRUE` and `requested_target`.
#'   Note that `c()` and `unlist()` drop attributes, so read them from each
#'   list element.
#'
#' @seealso [get_inflation_factor()], [parse_inflation_target()]
#'
#' @examples
#' \dontrun{
#' target <- parse_inflation_target("2026-04")
#' factors <- get_all_inflation_factors(
#'   state_name = "Alabama",
#'   inflation_df = inflation_df,
#'   meta_df = meta_state_data_df,
#'   child_care_inflation_df = child_care_inflation_df,
#'   target = target,
#'   on_missing_target = "ask"
#' )
#' factors$transportation_fixed
#' attr(factors$health_oop, "used_target")
#' }
#'
#' @export
get_all_inflation_factors <- function(state_name,
                                      inflation_df,
                                      meta_df,
                                      child_care_inflation_df,
                                      target,
                                      on_missing_target = c("ask", "latest", "error"),
                                      prompt_fn = readline) {
  on_missing_target <- match.arg(on_missing_target)
  factors <- list()

  categories <- c("transportation_fixed", "transportation_insurance",
                  "health_oop", "health_premium")
  for (cat in categories) {
    factors[[cat]] <- get_inflation_factor(
      data_point_name = cat,
      inflation_df = inflation_df,
      meta_df = meta_df,
      target = target,
      on_missing_target = on_missing_target,
      prompt_fn = prompt_fn
    )
  }

  factors[["child care"]] <- tryCatch(
    get_inflation_factor(
      data_point_name = "child care",
      inflation_df = inflation_df,
      meta_df = meta_df,
      child_care_inflation_df = child_care_inflation_df,
      state_name = state_name,
      target = target,
      on_missing_target = on_missing_target,
      prompt_fn = prompt_fn
    ),
    # Only "child care base inputs missing" becomes 1.0; everything else propagates.
    sss_child_care_base_missing = function(e) {
      warning("Child care inflation base not found for ", state_name, " (",
              conditionMessage(e), "). Using 1.0.", call. = FALSE)
      out <- 1.0
      attr(out, "defaulted") <- TRUE
      attr(out, "requested_target") <- target$label
      out
    }
  )

  factors
}
