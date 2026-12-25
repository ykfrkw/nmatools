# =============================================================================
# Review file: save the review judgements to JSON and start again from one
# =============================================================================
# Purpose: write the judgements of the Review stage to a JSON file and read
#          them back. The file holds one entry per CINeMA domain under
#          `domains`: `reporting_bias` (ROB-MEN, written here) and the other
#          domains and Confidence (_domain_staged.R). Version 1 files hold
#          `reporting_bias` only and still load.
# Inputs:  the ROB-MEN review state (_robmen_staged.R) and the comparisons,
#          estimates and treatments of the current analysis.
# Outputs: JSON text; a restored review state with the rows that did not fit.
# Depends: _robmen_staged.R (PAIR_FIELDS, ESTIMATE_FIELDS, ANSWER_FIELDS,
#          ROBMEN_*_LEVELS, new_robmen_review), _robmen_auto.R, jsonlite.

REVIEW_FILE_FORMAT <- "nmatools-review"
REVIEW_FILE_VERSION <- 2L
SAVED_STATUSES <- c("ok", "changed", "recheck")
REVIEW_FILE_NOT_REVIEW <- "This is not an nmatools review file."
REVIEW_FILE_NEWER <- "This review file was written by a newer nmatools."
REVIEW_FILE_UNREADABLE <- paste("This review file cannot be read: its contents are not in the",
                                "form nmatools writes. Nothing was loaded.")
REVIEW_FILE_ERRORS <- c(REVIEW_FILE_NOT_REVIEW, REVIEW_FILE_NEWER, REVIEW_FILE_UNREADABLE)
ANSWER_CHOICES <- list(grey = c("yes", "no", "unsure"), pub_bias = c("yes", "no", "unsure"),
                       registration = c("yes", "no", "unsure"),
                       unpublished = c("yes", "no", "none"))

records_to_list <- function(records) {
  lapply(seq_len(nrow(records)), function(i) as.list(records[i, , drop = FALSE]))
}

records_from_list <- function(items, fields) {
  records <- empty_records(fields)
  for (item in items) records <- put_record(records, item)
  records
}

robmen_review_to_list <- function(review) {
  values <- review$answers$values
  for (field in c("bias_order", "novel_agents")) {
    if (!is.null(values[[field]])) values[[field]] <- I(as.character(values[[field]]))
  }
  review$answers$values <- values
  list(answers = review$answers, is_step2_open = isTRUE(review$is_step2_open),
       pairs = records_to_list(review$pairs), estimates = records_to_list(review$estimates),
       counts = records_to_list(review$counts))
}

write_review_json <- function(domains, treatments, saved_at) {
  file <- list(format = REVIEW_FILE_FORMAT, version = REVIEW_FILE_VERSION,
               saved_at = saved_at, data = list(treatments = I(sort(treatments))),
               domains = domains)
  jsonlite::toJSON(file, auto_unbox = TRUE, pretty = TRUE, na = "null", null = "null",
                   digits = NA)
}

# Returns list(file, error); error is a sentence for the person.
read_review_json <- function(text) {
  file <- tryCatch(jsonlite::fromJSON(text, simplifyVector = FALSE), error = function(e) NULL)
  if (!is.list(file) || !identical(file$format, REVIEW_FILE_FORMAT)) {
    return(list(file = NULL, error = REVIEW_FILE_NOT_REVIEW))
  }
  version <- suppressWarnings(as.integer(file$version))
  if (!is_single_value(file$version) || !isTRUE(version <= REVIEW_FILE_VERSION)) {
    return(list(file = NULL, error = REVIEW_FILE_NEWER))
  }
  list(file = file, error = NULL)
}

# Shape checks for a parsed file (jsonlite, simplifyVector = FALSE): objects
# are named lists, arrays unnamed lists, and every stored value one scalar.
is_single_value <- function(value) {
  is.null(value) || (is.atomic(value) && length(value) <= 1)
}

is_object <- function(value) {
  is.list(value) && (length(value) == 0 || !is.null(names(value)))
}

is_array_of <- function(value, is_item) {
  if (is.null(value)) return(TRUE)
  is.list(value) && is.null(names(value)) && all(vapply(value, is_item, logical(1)))
}

is_flat_record <- function(item) {
  is_object(item) && all(vapply(item, is_single_value, logical(1)))
}

is_name <- function(value) is.character(value) && length(value) == 1

# Files from before names were always written as arrays hold one name as text.
is_name_list <- function(value) is_name(value) || is_array_of(value, is_name)

is_valid_answers <- function(answers) {
  if (is.null(answers)) return(TRUE)
  if (!is_object(answers) || !is_single_value(answers$is_confirmed) ||
      !is_single_value(answers$time)) return(FALSE)
  values <- answers$values
  if (is.null(values)) return(TRUE)
  is_object(values) && all(vapply(values[intersect(names(values), ANSWER_FIELDS)],
                                  is_single_value, logical(1))) &&
    is_name_list(values$bias_order) && is_name_list(values$novel_agents)
}

# TRUE when the reporting_bias entry has the shape nmatools writes.
is_valid_robmen_entry <- function(saved) {
  is_object(saved) && is_valid_answers(saved$answers) &&
    is_single_value(saved$is_step2_open) && is_array_of(saved$pairs, is_flat_record) &&
    is_array_of(saved$estimates, is_flat_record) && is_array_of(saved$counts, is_flat_record)
}

new_skipped <- function() {
  data.frame(part = character(), item = character(), reason = character(),
             stringsAsFactors = FALSE)
}

add_skipped <- function(skipped, part, item, reason) {
  rbind(skipped, data.frame(part = part, item = item, reason = reason,
                            stringsAsFactors = FALSE))
}

# A stored label is valid when it is "No bias detected", blank, or names one of
# the two treatments of the comparison.
is_valid_pair_label <- function(value, t1, t2, allow_blank = FALSE) {
  if (is.null(value) || is.na(value)) return(allow_blank)
  if (!nzchar(value)) return(allow_blank)
  value %in% pair_choices(t1, t2)
}

restore_pair <- function(item, pairs) {
  idx <- match(item$key %|na|% "", pairs$key)
  if (is.na(idx)) return("this comparison is not in the current data")
  t1 <- pairs$t1[idx]
  t2 <- pairs$t2[idx]
  if (!(item$status %|na|% "") %in% SAVED_STATUSES) return("unknown status")
  if (!is.null(item$q2) && !is.na(item$q2) && !item$q2 %in% c(t1, t2)) {
    return("the favoured treatment is not in this comparison")
  }
  has_valid_labels <- is_valid_pair_label(item$within, t1, t2, allow_blank = TRUE) &&
    is_valid_pair_label(item$across, t1, t2) && is_valid_pair_label(item$overall, t1, t2)
  if (!has_valid_labels) return("a judgement names a treatment not in this comparison")
  NULL
}

# Estimates may be labelled the other way round ("B vs A").
match_estimate_key <- function(key, keys) {
  reversed <- paste(rev(strsplit(key, " vs ", fixed = TRUE)[[1]]), collapse = " vs ")
  hit <- c(match(key, keys), match(reversed, keys))
  keys[hit[!is.na(hit)][1]]
}

restore_estimate <- function(item, key) {
  if (is.na(key)) return("this comparison is not in the current data")
  if (!(item$status %|na|% "") %in% SAVED_STATUSES) return("unknown status")
  is_valid <- (item$contrib %|na|% "") %in% ROBMEN_CONTRIB_LEVELS &&
    (item$sse %|na|% "") %in% ROBMEN_SSE_LEVELS && (item$final %|na|% "") %in% ROBMEN_FINAL_LEVELS
  if (!is_valid) return("a rating is not one of the ROB-MEN choices")
  NULL
}

restore_answers <- function(saved, treatments, skipped) {
  values <- list()
  for (field in ANSWER_FIELDS) {
    value <- saved$values[[field]] %|na|% ""
    if (value %in% ANSWER_CHOICES[[field]]) values[[field]] <- value
    else if (nzchar(value)) skipped <- add_skipped(skipped, "Answers", field, "unknown answer")
  }
  for (field in c("bias_order", "novel_agents")) {
    names_saved <- as.character(unlist(saved$values[[field]]))
    unknown <- setdiff(names_saved, treatments)
    if (length(unknown)) {
      skipped <- add_skipped(skipped, "Answers", field,
                             paste("not in the current data:", paste(unknown, collapse = ", ")))
    }
    values[[field]] <- intersect(names_saved, treatments)
  }
  answers <- list(is_confirmed = isTRUE(saved$is_confirmed), values = values,
                  time = saved$time %|na|% "")
  list(answers = answers, skipped = skipped)
}

# `pairs`: key, t1, t2 of the current comparisons; `estimate_keys`: current
# estimate labels. Returns list(review, skipped, error); error is set, and
# review NULL, when the entry is not in the shape nmatools writes.
restore_robmen_review <- function(saved, pairs, estimate_keys, treatments) {
  review <- new_robmen_review()
  skipped <- new_skipped()
  if (is.null(saved)) {
    return(list(review = review, skipped = add_skipped(skipped, "File", "reporting_bias",
                                                       "no ROB-MEN judgements in the file")))
  }
  if (!is_valid_robmen_entry(saved)) {
    return(list(review = NULL, skipped = skipped, error = REVIEW_FILE_UNREADABLE))
  }
  restored <- restore_answers(saved$answers %||% list(), treatments, skipped)
  review$answers <- restored$answers
  skipped <- restored$skipped
  review$is_step2_open <- isTRUE(saved$is_step2_open)
  for (item in saved$pairs) {
    problem <- restore_pair(item, pairs)
    if (is.null(problem)) review$pairs <- put_record(review$pairs, item)
    else skipped <- add_skipped(skipped, "Step 1", item$key %|na|% "?", problem)
  }
  for (item in saved$estimates) {
    key <- match_estimate_key(item$key %|na|% "", estimate_keys)
    problem <- restore_estimate(item, key)
    if (!is.null(problem)) {
      skipped <- add_skipped(skipped, "Step 2", item$key %|na|% "?", problem)
      next
    }
    item$key <- key
    review$estimates <- put_record(review$estimates, item)
  }
  for (item in saved$counts) {
    if ((item$key %|na|% "") %in% pairs$key) {
      review$counts <- rbind(review$counts, data.frame(
        key = item$key, k_sr = as.numeric(item$k_sr %|na|% NA),
        n_sr = as.numeric(item$n_sr %|na|% NA), stringsAsFactors = FALSE))
    } else {
      skipped <- add_skipped(skipped, "Study counts", item$key %|na|% "?",
                             "this comparison is not in the current data")
    }
  }
  list(review = review, skipped = skipped)
}
