# =============================================================================
# Several outcomes: the outcomes kept for the Kilim and Vitruvian plots
# =============================================================================
# Purpose: take a snapshot of an assessed network (estimates, ratings, arm
#          totals), keep a list of them, and write / read that list as JSON.
#          The file is plain numbers and text, so loading one runs no code.
# Inputs:  a netmeta object with its CINeMA ratings; the text of a saved file.
# Outputs: outcome records, JSON text, the input of kilim() and vitruvian().
# Depends: utils.R (get_model_type, get_model_part), _review_file.R (shape
#          checks), nmatools (arm table, event rate, pooled SD), jsonlite.

OUTCOME_FILE_FORMAT <- "nmatools-outcomes"
OUTCOME_FILE_VERSION <- 1L
OUTCOME_FILE_NOT <- "This is not a file of saved outcomes."
OUTCOME_FILE_NEWER <- "This file was written by a newer nmatools."
OUTCOME_FILE_UNREADABLE <- "This file cannot be read: its contents are not in the form nmatools writes."
OUTCOME_MEASURES <- c("OR", "RR", "SMD", "MD")
OUTCOME_MATRICES <- c("TE", "lower", "upper", "pval")
RATING_LEVELS <- c("High", "Moderate", "Low", "Very low")
OUTCOME_MAX_NAME <- 60L

is_event_measure <- function(sm) sm %in% c("OR", "RR")

clean_outcome_text <- function(text) {
  text <- gsub("[[:cntrl:]]+", " ", as.character(text %||% ""))
  if (length(text) != 1 || is.na(text)) return("")
  substr(trimws(text), 1, OUTCOME_MAX_NAME)
}

# Estimates of the chosen model, ratings against every treatment, and one row
# per arm without study names.
new_outcome <- function(net, merged, small_values, name, group = "", n_open = 0L,
                        saved_at = format(Sys.time(), "%Y-%m-%d %H:%M")) {
  model <- get_model_type(net)
  treatments <- as.character(net$trts)
  arms <- nmatools:::nma_arm_table(net)
  if (!is.null(arms)) arms <- arms[!is.na(arms$n) & !is.na(arms$event), ]
  outcome <- list(
    name = clean_outcome_text(name), group = clean_outcome_text(group), sm = net$sm,
    small_values = small_values, model = model,
    reference = net$reference.group, treatments = treatments)
  for (part in OUTCOME_MATRICES) {
    outcome[[part]] <- unname(get_model_part(net, part, model)[treatments, treatments])
  }
  outcome$pooled_sd <- if (identical(net$sm, "MD")) {
    tryCatch(suppressWarnings(nmatools:::.estimate_pooled_sd(net)), error = function(e) NULL)
  }
  outcome$arms <- if (is_event_measure(net$sm) && NROW(arms)) {
    data.frame(treat = arms$treat, event = arms$event, n = arms$n, stringsAsFactors = FALSE)
  }
  outcome$ratings <- data.frame(
    comparison = gsub(" vs ", ":", merged$comparison, fixed = TRUE),
    rating = ifelse(nzchar(merged$confidence), merged$confidence, merged$suggested_confidence),
    stringsAsFactors = FALSE)
  outcome$risks <- list()
  outcome$n_open <- as.integer(n_open)
  outcome$saved_at <- saved_at
  outcome
}

# Column title: the group tells two outcomes of the same name apart.
get_outcome_label <- function(outcome) {
  if (nzchar(outcome$group)) paste0(outcome$name, " (", outcome$group, ")") else outcome$name
}

find_outcome <- function(outcomes, name, group) {
  same <- vapply(outcomes, function(o) o$name == name && o$group == group, logical(1))
  which(same)[1]
}

# An outcome with the same name and group is replaced, keeping its place and
# the risks typed for it.
put_outcome <- function(outcomes, outcome) {
  at <- find_outcome(outcomes, outcome$name, outcome$group)
  if (is.na(at)) return(c(outcomes, list(outcome)))
  if (!length(outcome$risks)) outcome$risks <- outcomes[[at]]$risks
  outcomes[[at]] <- outcome
  outcomes
}

# Treatments every outcome has: only these can be the common reference.
get_shared_treatments <- function(outcomes) {
  if (!length(outcomes)) return(character())
  sort(Reduce(intersect, lapply(outcomes, `[[`, "treatments")))
}

# Pooled event rate of the reference arms; NA when it cannot be estimated.
estimate_outcome_risk <- function(outcome, reference) {
  arms <- outcome$arms[outcome$arms$treat == reference, ]
  if (!is_event_measure(outcome$sm) || !NROW(arms) || sum(arms$n) == 0) return(NA_real_)
  tryCatch(suppressWarnings(nmatools:::.pool_event_rate(arms$event, arms$n)),
           error = function(e) NA_real_)
}

# The typed risk wins; it belongs to the reference it was typed for.
get_outcome_risk <- function(outcome, reference) {
  outcome$risks[[reference]] %||% estimate_outcome_risk(outcome, reference)
}

# Why an outcome cannot be drawn as a risk, or "".
get_risk_problem <- function(outcome, reference) {
  if (identical(outcome$sm, "MD") && !isTRUE(outcome$pooled_sd > 0)) {
    return("standard deviation unknown")
  }
  if (is.na(get_outcome_risk(outcome, reference))) return("no risk entered")
  ""
}

# One element of the `outcomes` argument of kilim() and vitruvian().
as_outcome_spec <- function(outcome, id, reference, label, with_risk = FALSE) {
  net <- list(sm = outcome$sm, trts = outcome$treatments, reference.group = reference)
  for (part in OUTCOME_MATRICES) {
    net[[paste0(part, ".random")]] <- matrix(
      outcome[[part]], nrow = length(outcome$treatments),
      dimnames = list(outcome$treatments, outcome$treatments))
  }
  spec <- list(x = net, name = id, label = label, reference = reference,
               small_values = outcome$small_values,
               cinema = data.frame(Comparison = outcome$ratings$comparison,
                                   `Confidence rating` = outcome$ratings$rating,
                                   check.names = FALSE, stringsAsFactors = FALSE))
  if (nzchar(outcome$group)) spec$group <- outcome$group
  if (with_risk) {
    spec$cer <- get_outcome_risk(outcome, reference)
    spec$pooled_sd <- outcome$pooled_sd
  }
  spec
}

# Comparisons with `reference` that have an estimate but no rating.
get_unrated <- function(outcome, reference) {
  others <- setdiff(outcome$treatments, reference)
  has_rating <- vapply(others, function(trt) {
    keys <- c(paste0(trt, ":", reference), paste0(reference, ":", trt))
    any(outcome$ratings$comparison %in% keys & outcome$ratings$rating %in% RATING_LEVELS)
  }, logical(1))
  others[!has_rating]
}

# ---- File --------------------------------------------------------------------

write_outcomes_json <- function(outcomes, treatment_order = character(),
                                saved_at = format(Sys.time(), "%Y-%m-%d %H:%M")) {
  outcomes <- lapply(outcomes, function(outcome) {
    outcome$treatments <- I(outcome$treatments)
    if (!length(outcome$risks)) outcome$risks <- NULL
    outcome
  })
  jsonlite::toJSON(list(format = OUTCOME_FILE_FORMAT, version = OUTCOME_FILE_VERSION,
                        saved_at = saved_at, treatment_order = I(treatment_order),
                        outcomes = unname(outcomes)),
                   auto_unbox = TRUE, na = "null", null = "null", digits = NA, pretty = TRUE)
}

is_number <- function(value) is.numeric(value) && length(value) == 1 && is.finite(value)

read_outcome_matrix <- function(rows, size) {
  is_row <- function(row) {
    is.list(row) && length(row) == size &&
      all(vapply(row, function(value) is.null(value) || is_number(value), logical(1)))
  }
  if (!is.list(rows) || length(rows) != size || !all(vapply(rows, is_row, logical(1)))) {
    stop(OUTCOME_FILE_UNREADABLE)
  }
  t(vapply(rows, function(row) {
    vapply(row, function(value) if (is.null(value)) NA_real_ else as.numeric(value), numeric(1))
  }, numeric(size)))
}

# Rebuilds one record from parsed JSON, field by field; anything unexpected stops.
read_outcome <- function(item) {
  require_that <- function(ok) if (!isTRUE(ok)) stop(OUTCOME_FILE_UNREADABLE)
  require_that(is_object(item))
  require_that(is_name(item$name) && nzchar(clean_outcome_text(item$name)))
  require_that(is.null(item$group) || is_name(item$group))
  require_that(is_name(item$sm) && item$sm %in% OUTCOME_MEASURES)
  require_that(is_name(item$small_values) &&
                 item$small_values %in% c("desirable", "undesirable"))
  require_that(is_array_of(item$treatments, is_name) && length(item$treatments) >= 2)
  treatments <- unlist(item$treatments)
  require_that(!anyDuplicated(treatments) && all(nzchar(treatments)))

  outcome <- list(
    name = clean_outcome_text(item$name), group = clean_outcome_text(item$group),
    sm = item$sm, small_values = item$small_values,
    model = if (identical(item$model, "common")) "common" else "random",
    reference = if (is_name(item$reference)) item$reference, treatments = treatments)
  for (part in OUTCOME_MATRICES) {
    outcome[[part]] <- read_outcome_matrix(item[[part]], length(treatments))
  }
  if (is_number(item$pooled_sd)) outcome$pooled_sd <- item$pooled_sd

  is_arm <- function(arm) {
    is_flat_record(arm) && is_name(arm$treat) && arm$treat %in% treatments &&
      is_number(arm$event) && is_number(arm$n) && arm$event >= 0 && arm$event <= arm$n
  }
  require_that(is_array_of(item$arms, is_arm))
  if (length(item$arms)) {
    outcome$arms <- data.frame(
      treat = vapply(item$arms, `[[`, character(1), "treat"),
      event = vapply(item$arms, function(arm) as.numeric(arm$event), numeric(1)),
      n = vapply(item$arms, function(arm) as.numeric(arm$n), numeric(1)),
      stringsAsFactors = FALSE)
  }

  is_rating <- function(row) {
    is_flat_record(row) && is_name(row$comparison) &&
      (is.null(row$rating) || is_name(row$rating))
  }
  require_that(is_array_of(item$ratings, is_rating))
  outcome$ratings <- data.frame(
    comparison = vapply(item$ratings, `[[`, character(1), "comparison"),
    rating = vapply(item$ratings, function(row) row$rating %||% "", character(1)),
    stringsAsFactors = FALSE)

  require_that(is.null(item$risks) || is_object(item$risks))
  is_risk <- vapply(item$risks, function(risk) is_number(risk) && risk > 0 && risk < 1, logical(1))
  require_that(all(is_risk) && all(names(item$risks) %in% treatments))
  outcome$risks <- as.list(item$risks)
  outcome$n_open <- if (is_number(item$n_open)) as.integer(item$n_open) else 0L
  outcome$saved_at <- if (is_name(item$saved_at)) clean_outcome_text(item$saved_at) else ""
  outcome
}

# Returns list(outcomes, treatment_order, error); error is a sentence for the person.
read_outcomes_json <- function(text) {
  file <- tryCatch(jsonlite::fromJSON(text, simplifyVector = FALSE), error = function(e) NULL)
  if (!is.list(file) || !identical(file$format, OUTCOME_FILE_FORMAT)) {
    return(list(outcomes = NULL, error = OUTCOME_FILE_NOT))
  }
  if (!is_number(file$version)) return(list(outcomes = NULL, error = OUTCOME_FILE_UNREADABLE))
  if (file$version > OUTCOME_FILE_VERSION) return(list(outcomes = NULL, error = OUTCOME_FILE_NEWER))
  tryCatch({
    if (!is.list(file$outcomes) || !length(file$outcomes)) stop(OUTCOME_FILE_UNREADABLE)
    if (!is_array_of(file$treatment_order, is_name)) stop(OUTCOME_FILE_UNREADABLE)
    list(outcomes = lapply(unname(file$outcomes), read_outcome),
         treatment_order = unique(as.character(unlist(file$treatment_order))), error = NULL)
  }, error = function(e) list(outcomes = NULL, error = OUTCOME_FILE_UNREADABLE))
}
