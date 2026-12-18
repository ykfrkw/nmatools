# Purpose: One size factor for the network graph (nodes, lines and labels together).
# Inputs: the argument list built for netmeta::netgraph() and a factor from the slider.
# Outputs: the same list with sizes multiplied and enough outer margin to stay in frame.
# Depends: nothing (pure).

NETGRAPH_SCALE_RANGE <- c(0.5, 2)
NETGRAPH_SCALE_DEFAULT <- 1
NETGRAPH_BASE_LINE_WIDTH <- 5      # netgraph()'s own default for lwd
NETGRAPH_BASE_OFFSET <- 0.12       # label distance that keeps labels inside the frame
NETGRAPH_OFFSET_PER_SCALE <- 0.05  # larger nodes need more room around the ring

netgraph_clamp_scale <- function(scale) {
  scale <- suppressWarnings(as.numeric(scale))
  if (length(scale) != 1 || is.na(scale)) return(NETGRAPH_SCALE_DEFAULT)
  min(max(scale, NETGRAPH_SCALE_RANGE[1]), NETGRAPH_SCALE_RANGE[2])
}

# Multiplies node size, line width and label size by `scale`. The label offset
# grows with the factor so nodes and labels never run past the plot frame.
netgraph_apply_scale <- function(args, scale) {
  scale <- netgraph_clamp_scale(scale)
  # [[ ]] not $: `args$cex` would partial-match `cex.points` and scale it twice.
  args[["cex.points"]] <- (args[["cex.points"]] %||% 1) * scale
  args[["lwd"]] <- (args[["lwd"]] %||% NETGRAPH_BASE_LINE_WIDTH) * scale
  args[["cex"]] <- (args[["cex"]] %||% 1) * scale
  args[["cex.number.of.studies"]] <- (args[["cex.number.of.studies"]] %||% 1) * scale
  args[["offset"]] <- NETGRAPH_BASE_OFFSET + NETGRAPH_OFFSET_PER_SCALE * (scale - 1)
  args
}
