# =============================================================================
# theme_paper.R
#
# Common ggplot2 theme for all figures of the paper: serif font (close to
# the LaTeX default), minimal grid. Source this file in every plotting script.
# =============================================================================

theme_paper <- function(base_size = 8) {
  theme_minimal(base_size = base_size, base_family = "serif") +
    theme(panel.grid.minor = element_blank(),
          panel.grid.major = element_line(linewidth = 0.2, colour = "grey88"),
          strip.text       = element_text(size = rel(0.85), hjust = 0, face = "bold"),
          axis.text        = element_text(size = rel(0.75), colour = "grey30"),
          plot.background  = element_rect(fill = "white", colour = NA))
}

# Colour for single-series line plots
line_colour <- "#1f3b5a"
