# =============================================================================
# _network_fit.R - fit the network and weight its studies
# =============================================================================
# Purpose: call netmeta() so that the REML / ML heterogeneity variance accounts
#          for the correlation of contrasts from the same multi-arm study, and
#          split the contribution of a direct comparison over its studies.
# Inputs:  contrast rows (studlab, t1, t2, y = effect of t1 versus t2, se) as made
#          by Module A, with the arm data (ARM_COLUMNS) where it is known.
# Outputs: a netmeta object that keeps the known arm data in `$data`; the contrast rows with `direct_key` and `iv_share`.
# Depends: netmeta, metafor, _robmen_nmr_multiarm.R (prepare_nmr_contrasts).
#
# netmeta() treats the contrasts of a multi-arm study as independent when it
# estimates tau^2 by REML / ML from TE and seTE alone; it needs the arm data to
# know their covariance. Data uploaded as contrasts have no arm data, so tau^2
# is then estimated here with the covariance recovered from the variances of all
# pairs of the study, and passed on as `tau.preset`.
# =============================================================================

ARM_COLUMNS <- list(
  binary     = c("event1", "event2", "incr"),
  continuous = c("mean1", "mean2", "sd1", "sd2")
)

get_arm_arguments <- function(df) {
  has <- function(columns) all(columns %in% names(df)) && !anyNA(df[columns])
  if (!has(c("n1", "n2"))) return(NULL)
  for (columns in ARM_COLUMNS) {
    if (has(columns)) return(as.list(df[c("n1", "n2", columns)]))
  }
  NULL
}

# Keep the known arm data in `net$data`, where event rates, pooled SDs and
# participants are read (nma_arm_table() of the package). Added after the fit, so
# the estimates cannot change. netmeta() orders the pair in its own dotted columns
# but keeps the rows, so the arms are stored with their own treatment columns.
keep_arm_data <- function(net, df) {
  columns <- intersect(c("n1", "n2", "event1", "event2"), names(df))
  if (!all(c("n1", "n2") %in% columns) || !identical(NROW(net$data), nrow(df))) return(net)
  net$data[c("treat1", "treat2")] <- lapply(df[c("t1", "t2")], as.character)
  net$data[columns] <- df[columns]
  net
}

has_multiarm_study <- function(df) {
  any(vapply(split(df, as.character(df$studlab)),
             function(rows) length(unique(c(rows$t1, rows$t2))) > 2, logical(1)))
}

# tau of the usual contrast-based model: one heterogeneity variance, correlation
# 0.5 between the contrasts of a study. NULL when it cannot be estimated.
estimate_multiarm_tau <- function(df, reference, method) {
  rows <- data.frame(studlab = as.character(df$studlab), t1 = as.character(df$t1),
                     t2 = as.character(df$t2), y = df$y, vi = df$se^2)
  prepared <- prepare_nmr_contrasts(rows, reference)
  dat <- prepared$dat
  basic <- setdiff(sort(unique(c(dat$t1, dat$t2))), reference)
  X <- vapply(basic, function(trt) (dat$t2 == trt) - (dat$t1 == trt), numeric(nrow(dat)))
  X <- matrix(X, nrow(dat))
  fit <- tryCatch(
    metafor::rma.mv(yi = -dat$y, V = prepared$V, mods = ~ X - 1,
                    random = ~ t2 | studlab, struct = "CS", rho = 0.5,
                    method = method, data = dat),
    error = function(e) NULL)
  if (is.null(fit)) NULL else sqrt(fit$tau2)
}

fit_network <- function(df, reference, sm, model_type, method_tau) {
  arguments <- list(
    TE = df$y, seTE = df$se, treat1 = df$t1, treat2 = df$t2, studlab = df$studlab,
    reference.group = reference, sm = sm,
    common = model_type == "common", random = model_type == "random",
    method.tau = method_tau, details.chkmultiarm = FALSE)
  if (method_tau %in% c("REML", "ML") && has_multiarm_study(df)) {
    arm_arguments <- get_arm_arguments(df)
    if (is.null(arm_arguments)) {
      arguments$tau.preset <- estimate_multiarm_tau(df, reference, method_tau)
      if (is.null(arguments$tau.preset)) {
        warning("The heterogeneity variance ignores the correlation within multi-arm studies.",
                call. = FALSE)
      }
    } else {
      arguments <- c(arguments, arm_arguments)
    }
  }
  keep_arm_data(do.call(netmeta::netmeta, arguments), df)
}

# ----------------------------------------------------------------------------
# build_study_iv_table: tag each contrast row with its direct comparison and its
# share of that comparison's weight, to split the contribution of a direct
# comparison over its studies. The weights are those of the network model, as in
# the official application (studycontribution.R of flow_contribution) and in
# netcontrib(study = TRUE): 1 / (seTE.adj^2 + tau^2), with the reduced weights of
# multi-arm studies and tau = 0 in the common-effect model.
# ----------------------------------------------------------------------------
build_study_iv_table <- function(df, net, model_type) {
  make_pair <- function(a, b) paste(pmin(a, b), pmax(a, b), sep = ":")
  df$direct_key <- make_pair(as.character(df$t1), as.character(df$t2))
  row_key <- paste(df$studlab, df$direct_key, sep = "\r")
  net_key <- paste(net$studlab, make_pair(net$treat1, net$treat2), sep = "\r")
  se_adjusted <- net$seTE.adj.common[match(row_key, net_key)]
  tau <- if (model_type == "random") net$tau else 0
  df$iv_w <- 1 / (se_adjusted^2 + tau^2)
  df$iv_share <- df$iv_w / stats::ave(df$iv_w, df$direct_key,
                                      FUN = function(w) sum(w, na.rm = TRUE))
  df
}
