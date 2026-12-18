# Purpose: Launch the app with data from R.
# Inputs: Study data and analysis settings.
# Outputs: A Shiny app.
# Depends: app.R UI, server factory and data conversion helpers.
# =============================================================================
# launch_nma_evaluator() — R-side data injection
# =============================================================================
# Usage (from RStudio):
#   source("app.R")
#   launch_nma_evaluator(data = my_df, format = "binary", effect_measure = "OR")
#
# Arguments:
#   data           — data.frame. Must match column requirements for 'format'.
#   format         — "continuous" | "binary" | "pairwise"
#   effect_measure — "SMD" | "MD" | "OR" | "RR"
#   launch         — if TRUE (default), starts the app immediately via runApp()
#   robmen         — optional list of ROB-MEN defaults (bias_order,
#                    novel_agents, no_grey_lit, prior_pub_bias, registration,
#                    unpub_consistent, ...); see ?nmatools::cinema
#
# Returns invisibly: the shinyApp object (useful for shinyapps.io deployment).
# =============================================================================
launch_nma_evaluator <- function(
  data,
  format         = c("continuous", "binary", "pairwise"),
  effect_measure = c("SMD", "MD", "OR", "RR"),
  launch         = TRUE,
  robmen         = NULL
) {
  format         <- match.arg(format)
  effect_measure <- match.arg(effect_measure)

  if (!is.data.frame(data)) stop("`data` must be a data.frame.")

  # Normalize names + alias detection + ROB/indirectness auto-mapping
  # (same as Module A's upload path)
  data <- normalize_injected_data(data, format)

  # Convert to pairwise format using Module A helpers
  result <- switch(format,
    continuous = convert_continuous(data, effect_measure),
    binary     = convert_binary(data, effect_measure),
    pairwise   = convert_pairwise(data)
  )

  if (!is.null(result$error)) {
    stop("Data validation failed: ", result$error)
  }

  initial_data <- list(
    result         = result,
    format         = format,
    effect_measure = effect_measure
  )

  app <- shinyApp(ui = ui, server = make_server(initial_data, robmen_defaults = robmen))
  if (launch) shiny::runApp(app)
  invisible(app)
}
