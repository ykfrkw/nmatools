# utils_data.R — internal data preparation helpers

# ── NSE helper ────────────────────────────────────────────────────────────────

# Convert a substitute()-captured expression to a column name string.
# Accepts:
#   - symbol  → "col"   (user writes: studlab = my_col)
#   - string  → "col"   (user writes: studlab = "my_col")
#   - NULL    → NULL    (optional argument not supplied)
# Usage inside a function: .nse_col(substitute(arg))
.nse_col <- function(x) {
  if (is.null(x)) return(NULL)
  if (is.character(x) && length(x) == 1L) return(x)
  if (is.symbol(x)) return(as.character(x))
  stop(
    "Column name must be an unquoted name (e.g. `studlab = id`) ",
    "or a single string (e.g. `studlab = \"id\"`). Got: ", class(x)[1L]
  )
}


# Numeric version of a data column. Factors and text are converted by their
# label (as.numeric() on a factor returns level numbers). Blank text and "NA"
# count as missing; any other text that is not a number is an error.
.as_numeric_col <- function(x, col) {
  if (is.numeric(x)) return(x)
  if (is.logical(x)) return(as.numeric(x))
  txt <- trimws(as.character(x))
  out <- suppressWarnings(as.numeric(txt))
  bad <- is.na(out) & !is.na(txt) & !(txt %in% c("", "NA"))
  if (any(bad)) {
    stop("Column `", col, "` must be numeric. Not a number: ",
         paste0("\"", utils::head(unique(txt[bad]), 5L), "\"", collapse = ", "),
         ".", call. = FALSE)
  }
  out
}

# Drop arm rows with a missing value in `cols`, before arms are pooled, so that
# an incomplete row cannot remove a complete arm. Studies that keep other rows
# are named in a warning; studies that do not report the outcome at all (normal
# in multi-outcome data) in a message.
.drop_incomplete_rows <- function(df, cols) {
  missing_row <- !stats::complete.cases(df[cols])
  if (!any(missing_row)) return(df)
  study   <- as.character(df$studlab)
  partial <- missing_row & study %in% study[!missing_row]
  if (any(partial)) {
    warning(
      "Rows with missing data dropped: ",
      paste(unique(paste0(study[partial], " (", df$treatment[partial], ")")),
            collapse = ", "),
      ". The other rows of these studies are kept.",
      call. = FALSE
    )
  }
  if (any(missing_row & !partial)) {
    message("[ netmetawrap ] Studies without data for this outcome: ",
            paste(unique(study[missing_row & !partial]), collapse = ", "))
  }
  df[!missing_row, , drop = FALSE]
}

# Name the arms that .prepare_data() is about to pool.
.warn_pooled_arms <- function(df) {
  arm <- paste0(df$studlab, " (", df$treatment, ")")
  dup <- unique(arm[duplicated(df[c("studlab", "treatment")])])
  if (length(dup) > 0L) {
    warning(
      "Several rows with the same study and treatment were pooled into one ",
      "arm: ", paste(dup, collapse = ", "),
      ". This is right for dose arms, but repeated time points or different ",
      "trials with the same label would be counted wrongly.",
      call. = FALSE
    )
  }
  invisible(dup)
}

# Combine multiple arms with same study/treatment into one row.
# For binary: sum n and event.
# For continuous: pooled mean and SD (within + between variance).
.combine_arms_binary <- function(sub_data) {
  if (nrow(sub_data) == 1L) return(sub_data)
  data.frame(
    studlab   = sub_data$studlab[1L],
    treatment = sub_data$treatment[1L],
    n         = sum(sub_data$n),
    event     = sum(sub_data$event)
  )
}

.combine_arms_continuous <- function(sub_data) {
  if (nrow(sub_data) == 1L) return(sub_data)
  n_total    <- sum(sub_data$n)
  mean_total <- sum(sub_data$n * sub_data$mean_val) / n_total
  ss_within  <- sum((sub_data$n - 1L) * sub_data$sd_val^2)
  ss_between <- sum(sub_data$n * (sub_data$mean_val - mean_total)^2)
  sd_pooled  <- sqrt((ss_within + ss_between) / (n_total - 1L))
  data.frame(
    studlab   = sub_data$studlab[1L],
    treatment = sub_data$treatment[1L],
    n         = n_total,
    mean_val  = mean_total,
    sd_val    = sd_pooled
  )
}

# Prepare arm-level data frame with standardised column names.
# Returns data with columns: studlab, treatment, n, [event | mean_val + sd_val]
.prepare_data <- function(data, studlab, treat, n, event, mean_col, sd_col,
                          is_binary) {
  if (is_binary) {
    df <- data |>
      dplyr::select(
        studlab   = dplyr::all_of(studlab),
        treatment = dplyr::all_of(treat),
        n         = dplyr::all_of(n),
        event     = dplyr::all_of(event)
      ) |>
      dplyr::filter(!is.na(treatment))
    df$n     <- round(.as_numeric_col(df$n, n), 0L)
    df$event <- round(.as_numeric_col(df$event, event), 0L)
    df       <- .drop_incomplete_rows(df, c("n", "event"))
    .warn_pooled_arms(df)

    df <- df |>
      dplyr::group_split(studlab, treatment) |>
      purrr::map_dfr(.combine_arms_binary) |>
      dplyr::arrange(studlab, treatment)
  } else {
    df <- data |>
      dplyr::select(
        studlab   = dplyr::all_of(studlab),
        treatment = dplyr::all_of(treat),
        n         = dplyr::all_of(n),
        mean_val  = dplyr::all_of(mean_col),
        sd_val    = dplyr::all_of(sd_col)
      ) |>
      dplyr::filter(!is.na(treatment))
    df$n        <- .as_numeric_col(df$n, n)
    df$mean_val <- .as_numeric_col(df$mean_val, mean_col)
    df$sd_val   <- .as_numeric_col(df$sd_val, sd_col)
    df          <- .drop_incomplete_rows(df, c("n", "mean_val", "sd_val"))
    .warn_pooled_arms(df)

    df <- df |>
      dplyr::group_split(studlab, treatment) |>
      purrr::map_dfr(.combine_arms_continuous) |>
      dplyr::mutate(n = round(n, 0L)) |>
      dplyr::arrange(studlab, treatment)
  }
  df
}

# Auto-select reference group: treatment with the largest total n.
.auto_reference <- function(df) {
  df |>
    dplyr::group_by(treatment) |>
    dplyr::summarise(total_n = sum(n, na.rm = TRUE), .groups = "drop") |>
    dplyr::arrange(dplyr::desc(total_n)) |>
    dplyr::slice(1L) |>
    dplyr::pull(treatment)
}
