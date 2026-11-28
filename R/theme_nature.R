# Figure theme (Nature house style)

library(ggplot2)

# ---- Widths (mm) and conversion for knitr's fig-width (inches) ----
nature_mm <- c(single = 89, double = 183,
               text = 165)   # text block of the manuscript PDF (US Letter, 1-in margins)
mm_to_in  <- function(mm) mm / 25.4

# ---- Colours ----
# Black = data, blue = oral / model, grey = context, vermilion = second series
nature_col <- c(
  ink         = "#1a1a1a",
  accent      = "#0072B2",  # Okabe-Ito blue
  accent_pale = "#cfe3f1",  # IQR band, oral (Figure 1)
  grey        = "#9aa1a8",
  grey_dark   = "#6e767e",  # written bars (Figure 2)
  grey_pale   = "#e3e6e9",  # IQR band, written (Figure 1)
  second      = "#D55E00"   # Okabe-Ito vermilion
)

# ---- Font ----
# Helvetica: built into R's pdf device, metrically identical to Arial
nature_family <- "Helvetica"

# ---- Theme ----
theme_nature <- function(base_size = 7, base_family = nature_family) {
  theme_classic(
    base_size      = base_size,
    base_family    = base_family,
    base_line_size = 0.25,              # about 0.5 pt
    base_rect_size = 0.25,
    ink            = nature_col[["ink"]],
    paper          = "white",
    accent         = nature_col[["accent"]]
  ) +
    theme(
      # Default text size of geom_text()/annotate(), in points
      geom              = element_geom(fontsize = 6, family = base_family),
      axis.text         = element_text(size = 6, colour = nature_col[["ink"]]),
      axis.title        = element_text(size = 7),
      axis.ticks.length = unit(1, "mm"),
      panel.grid        = element_blank(),
      # No legend by default
      legend.position   = "none",
      legend.title      = element_blank(),
      legend.text       = element_text(size = 6),
      legend.key.size   = unit(3, "mm"),
      # Facet strips: left-aligned, no box (cohort label next to the panel letter)
      strip.background  = element_blank(),
      strip.text        = element_text(size = 7, hjust = 0, colour = nature_col[["ink"]]),
      # Panel letters a/b (patchwork tags): bold lowercase, 8 pt
      plot.tag          = element_text(size = 8, face = "bold"),
      plot.margin       = margin(2, 2, 2, 2, unit = "mm")
    )
}
