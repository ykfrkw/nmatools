# =============================================================================
# Staged review of the other CINeMA domains: judgements and their status
# =============================================================================
# Purpose: keep the person's confirmation of every comparison in domains 1 and
#          3-6 and of the final confidence (7), the rule confirmations of
#          domains 1 and 3, and derive the status each row shows (not yet
#          confirmed, confirmed, confirmed with a change, check again).
# Inputs:  plain values and data.frames; no Shiny state.
# Outputs: the domain review (a list) and helper values.
# Depends: _robmen_staged.R (ROBMEN_DONE, empty_records, has_text, as_text,
#          %|na|%), _review.R (get_choices, review_names).

STAGED_DOMAINS <- c(1L, 3L, 4L, 5L, 6L, 7L)
RULE_DOMAINS <- c(1L, 3L)
# Domains whose rule or test already gives every row a suggestion: one click can accept them all.
BULK_DOMAINS <- 3:6
ACCEPT_ACTION <- "Accepted suggestion"
DEFAULT_DOMAIN_RULE <- "average"
DOMAIN_RECORD_FIELDS <- c("domain", "key", "value", "suggested", "basis", "reason", "status",
                          "time")
DOMAIN_REASON_NEEDED <- "Add a reason for the change."
DOMAIN_UNKNOWN_CHOICE <- "Choose one of the listed judgements."

new_domain_rule <- function() list(is_confirmed = FALSE, value = "", threshold = NA_real_, time = "")

new_domain_review <- function() {
  list(rules = list(`1` = new_domain_rule(), `3` = new_domain_rule()),
       records = empty_records(DOMAIN_RECORD_FIELDS))
}

# The choices of a domain; a suggestion outside them ("Not assessed" when the
# data have no indirectness column) can be confirmed as it is.
get_domain_choices <- function(domain, suggestion = NULL) {
  choices <- get_choices(domain)
  extra <- setdiff(stats::na.omit(as.character(suggestion)), c(choices, ""))
  c(choices, unique(extra))
}

# What the confirmation rested on. When it changes (a new rule, δ, or an
# earlier domain), the row is shown as "check again".
build_domain_basis <- function(suggestion, context = "") {
  paste(context, suggestion, sep = " | ")
}

get_domain_records <- function(review, domain) {
  records <- review$records
  records[records$domain == as.character(domain), , drop = FALSE]
}

get_domain_record <- function(review, domain, key) {
  records <- get_domain_records(review, domain)
  idx <- match(key, records$key)
  if (is.na(idx)) NULL else as.list(records[idx, , drop = FALSE])
}

put_domain_record <- function(review, record) {
  records <- review$records
  is_same <- records$domain == as.character(record$domain) & records$key == record$key
  row <- lapply(DOMAIN_RECORD_FIELDS, function(field) as_text(record[[field]]))
  row <- as.data.frame(stats::setNames(row, DOMAIN_RECORD_FIELDS), stringsAsFactors = FALSE)
  review$records <- rbind(records[!is_same, , drop = FALSE], row)
  review
}

# `basis_now`: one value per key. A confirmed row whose basis has moved is
# looked at again.
get_domain_status <- function(review, domain, keys, basis_now) {
  records <- get_domain_records(review, domain)
  idx <- match(keys, records$key)
  status <- ifelse(is.na(idx), "todo", records$status[idx])
  is_moved <- !is.na(idx) & status %in% ROBMEN_DONE & records$basis[idx] != basis_now
  status[is_moved] <- "recheck"
  status
}

is_rule_pending <- function(review, domain, value, threshold = NA_real_) {
  if (!domain %in% RULE_DOMAINS) return(FALSE)
  if (identical(value, DEFAULT_DOMAIN_RULE) && is.na(threshold %|na|% NA_real_)) return(FALSE)
  rule <- review$rules[[as.character(domain)]]
  is_same_threshold <- identical(as.numeric(rule$threshold) %|na|% NA_real_,
                                 as.numeric(threshold) %|na|% NA_real_)
  !isTRUE(rule$is_confirmed) || !identical(rule$value, value %||% "") || !is_same_threshold
}

confirm_domain_rule <- function(review, domain, value, threshold, time) {
  review$rules[[as.character(domain)]] <- list(
    is_confirmed = TRUE, value = value %||% "", threshold = as.numeric(threshold %||% NA_real_),
    time = time)
  review
}

# Returns list(review, error). A value other than the suggestion needs a reason.
confirm_domain_row <- function(review, domain, key, value, suggestion, basis, reason, time) {
  value <- as_text(value)
  if (is.na(value) || !value %in% get_domain_choices(domain, suggestion)) {
    return(list(review = review, error = DOMAIN_UNKNOWN_CHOICE))
  }
  is_changed <- !identical(value, suggestion)
  if (is_changed && !has_text(reason)) {
    return(list(review = review, error = DOMAIN_REASON_NEEDED))
  }
  record <- list(domain = domain, key = key, value = value, suggested = suggestion,
                 basis = basis, reason = if (is_changed) trimws(reason) else "",
                 status = if (is_changed) "changed" else "ok", time = time)
  list(review = put_domain_record(review, record), error = NULL)
}

# Rows the bulk button may confirm: not confirmed yet (or confirmed as suggested and now to be
# looked at again) and with a suggestion that is one of the choices. Changed rows and rows that
# need a human decision ("Not assessed") are left alone. `rows`: comparison, suggestion, basis.
get_bulk_candidates <- function(review, domain, rows) {
  none <- rows[0, c("comparison", "suggestion", "basis"), drop = FALSE]
  if (!domain %in% BULK_DOMAINS) return(none)
  status <- get_domain_status(review, domain, rows$comparison, rows$basis)
  records <- get_domain_records(review, domain)
  record_status <- records$status[match(rows$comparison, records$key)]
  is_open <- status == "todo" | (status == "recheck" & record_status %in% "ok")
  has_suggestion <- !is.na(rows$suggestion) & rows$suggestion %in% get_choices(domain)
  rows[is_open & has_suggestion, c("comparison", "suggestion", "basis"), drop = FALSE]
}

# Confirms every candidate with its own suggestion. Returns list(review, accepted).
accept_domain_suggestions <- function(review, domain, rows, time) {
  accepted <- get_bulk_candidates(review, domain, rows)
  for (i in seq_len(nrow(accepted))) {
    review <- confirm_domain_row(review, domain, accepted$comparison[i], accepted$suggestion[i],
                                 accepted$suggestion[i], accepted$basis[i], "", time)$review
  }
  list(review = review, accepted = accepted)
}

has_domain_judgements <- function(review) {
  is_rule_confirmed <- vapply(review$rules, function(rule) isTRUE(rule$is_confirmed), logical(1))
  nrow(review$records) > 0 || any(is_rule_confirmed)
}

# One line per domain: how many rows are confirmed and what is left.
summarise_domain <- function(status, is_rule_pending = FALSE) {
  done <- sum(status %in% ROBMEN_DONE)
  left <- length(status) - done + as.integer(isTRUE(is_rule_pending))
  list(n = length(status), done = done, left = as.integer(left),
       is_rule_pending = isTRUE(is_rule_pending), is_done = left == 0L)
}

# The rows the right panel and the table show. `rows`: comparison, value
# (current final), suggestion, basis, explain, cells (list of HTML strings).
build_domain_rows <- function(domain, rows, review) {
  status <- get_domain_status(review, domain, rows$comparison, rows$basis)
  lapply(seq_len(nrow(rows)), function(i) {
    record <- get_domain_record(review, domain, rows$comparison[i])
    is_major <- rows$suggestion[i] %in% c("Major concerns", "Very low")
    list(id = safe_row_id(paste0("d", domain, "_"), rows$comparison[i]),
         key = rows$comparison[i], name = rows$comparison[i], suggest = rows$suggestion[i],
         value = rows$value[i], choices = get_domain_choices(domain, rows$suggestion[i]),
         explain = rows$explain[i], cells = I(as.character(rows$cells[[i]])),
         why = if (status[i] == "recheck") "an earlier judgement changed"
               else if (is_major) "suggested judgement is the lowest" else "",
         is_closer = is_major || status[i] == "recheck",
         status = status[i],
         record = if (is.null(record)) NULL else record[c("value", "reason", "status")])
  })
}

# ---------- review file ----------
domain_review_to_list <- function(review) {
  entries <- list()
  for (domain in STAGED_DOMAINS) {
    records <- get_domain_records(review, domain)
    entry <- list(rows = lapply(seq_len(nrow(records)), function(i) {
      as.list(records[i, setdiff(DOMAIN_RECORD_FIELDS, "domain"), drop = FALSE])
    }))
    if (domain %in% RULE_DOMAINS) entry$rule <- review$rules[[as.character(domain)]]
    entries[[review_cols[domain]]] <- entry
  }
  entries
}

is_valid_domain_entry <- function(entry) {
  is_object(entry) && is_array_of(entry$rows, is_flat_record) &&
    (is.null(entry$rule) || is_flat_record(entry$rule))
}

restore_domain_row <- function(item, domain, keys) {
  if (!(item$key %|na|% "") %in% keys) return("this comparison is not in the current data")
  if (!(item$status %|na|% "") %in% SAVED_STATUSES) return("unknown status")
  choices <- get_domain_choices(domain, item$suggested %|na|% NULL)
  if (!(item$value %|na|% "") %in% choices) return("the judgement is not one of the choices")
  # Without the basis the row could never be told to look again.
  if (!has_text(item$basis %|na|% "")) return("what the judgement rests on is missing")
  is_changed <- identical(item$status, "changed")
  if (is_changed && !has_text(item$reason %|na|% "")) return("the reason for the change is missing")
  NULL
}

# `domains`: the `domains` entry of a review file; `keys`: current comparison
# labels. Files with ROB-MEN judgements only restore nothing here.
# Returns list(review, skipped, error).
restore_domain_review <- function(domains, keys) {
  review <- new_domain_review()
  skipped <- new_skipped()
  for (domain in STAGED_DOMAINS) {
    entry <- domains[[review_cols[domain]]]
    if (is.null(entry)) next
    if (!is_valid_domain_entry(entry)) {
      return(list(review = NULL, skipped = skipped, error = REVIEW_FILE_UNREADABLE))
    }
    if (!is.null(entry$rule) && domain %in% RULE_DOMAINS) {
      rule <- entry$rule
      review$rules[[as.character(domain)]] <- list(
        is_confirmed = isTRUE(rule$is_confirmed), value = rule$value %|na|% "",
        threshold = suppressWarnings(as.numeric(rule$threshold %|na|% NA)),
        time = rule$time %|na|% "")
    }
    for (item in entry$rows) {
      problem <- restore_domain_row(item, domain, keys)
      if (!is.null(problem)) {
        skipped <- add_skipped(skipped, review_names[domain], item$key %|na|% "?", problem)
        next
      }
      item$domain <- domain
      review <- put_domain_record(review, item)
    }
  }
  list(review = review, skipped = skipped, error = NULL)
}
