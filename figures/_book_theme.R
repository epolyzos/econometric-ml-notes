##################################################
#  Common figure style for the book
#  Econometric Methods and Machine Learning for Finance and Economics
#
#  Sourced by every chapter figure script.  Defines the palette,
#  the ggplot2 theme, the font and a helper that saves each figure
#  as PDF (for LaTeX) and PNG (for preview) in a "Figures" folder
#  relative to the current working directory.
##################################################

library(ggplot2)

# ------------------------------------------------
# Palette: matches the schematic figures (navy, sage and sand on greys)
# Every element is also distinguished by line type, shape or
# lightness, so the figures remain readable in grayscale.
# ------------------------------------------------
book_cols <- c(
  ink        = "#20242A",  # text, axes, reference lines, secondary series
  navy       = "#355C83",  # focus series (the one the text discusses)
  brown      = "#8A5928",  # second highlighted series
  sage       = "#81AAA4",  # background points, comparison series
  sand       = "#E8BC77",  # targets, forecasts, second category
  sand_light = "#F4DEB9",  # shaded regions
  mid        = "#777777",  # comparison series
  light      = "#BFBFBF",  # tertiary series, placebo lines
  fill       = "#F1F2F3"   # bands, unused cells
)

# ------------------------------------------------
# Font: STIX (as in the schematic figures), else Times, else serif
# ------------------------------------------------
book_font <- local({
  candidates <- c("STIX Two Text", "STIXGeneral", "Times New Roman", "Times")
  available  <- tryCatch(unique(systemfonts::system_fonts()$family),
                         error = function(e) character(0))
  hit <- candidates[candidates %in% available]
  if (length(hit) > 0) hit[1] else "serif"
})

# ------------------------------------------------
# Sizes, in inches.  The book text width is 6.5in; figures are
# normally included at 0.6\textwidth, and at full width only when
# several panels sit side by side.
# ------------------------------------------------
book_width <- c(narrow = 0.6 * 6.5, wide = 6.5)

# Line widths (ggplot2 linewidth units)
book_lw <- c(main = 0.45, thin = 0.25, axis = 0.3)

# ------------------------------------------------
# Theme
# ------------------------------------------------
theme_book <- function(base_size = 8, base_family = book_font) {
  theme_classic(base_size = base_size, base_family = base_family) +
    theme(
      text              = element_text(colour = book_cols[["ink"]]),
      axis.line         = element_line(colour = book_cols[["ink"]],
                                       linewidth = book_lw[["axis"]]),
      axis.ticks        = element_line(colour = book_cols[["ink"]],
                                       linewidth = book_lw[["axis"]]),
      axis.ticks.length = unit(2, "pt"),
      axis.text         = element_text(size = rel(0.9),
                                       colour = book_cols[["ink"]]),
      axis.title        = element_text(size = rel(1)),
      plot.title        = element_text(size = rel(1.05), hjust = 0,
                                       margin = margin(b = 4)),
      plot.title.position = "plot",
      plot.margin       = margin(4, 6, 4, 4),
      panel.grid        = element_blank(),
      strip.background  = element_blank(),
      strip.text        = element_text(size = rel(0.95), hjust = 0,
                                       margin = margin(b = 2, t = 2)),
      legend.position   = "bottom",
      legend.title      = element_blank(),
      legend.text       = element_text(size = rel(0.9)),
      legend.key.width  = unit(16, "pt"),
      legend.key.height = unit(8, "pt"),
      legend.margin     = margin(0, 0, 0, 0),
      legend.box.margin = margin(-4, 0, 0, 0),
      legend.background = element_blank(),
      legend.key        = element_blank()
    )
}

# Axis labels with a true minus sign, as in the schematic figures
book_labels <- scales::label_number(style_negative = "minus")

# Panel title in the house form "(a) Title"
panel_title <- function(letter, text) paste0("(", letter, ") ", text)

# ------------------------------------------------
# Save helper
#   width: "narrow", "wide" or a number in inches
#   Writes Figures/<name>.pdf and Figures/<name>.png
# ------------------------------------------------
fig_dir <- "Figures"

save_book_fig <- function(plot, name, width = "narrow", height = 2.4,
                          dpi = 350) {
  dir.create(fig_dir, showWarnings = FALSE, recursive = TRUE)
  w <- if (is.character(width)) book_width[[width]] else width

  ggsave(file.path(fig_dir, paste0(name, ".pdf")), plot = plot,
         width = w, height = height, units = "in", device = cairo_pdf)

  png_device <- if (requireNamespace("ragg", quietly = TRUE)) ragg::agg_png else "png"
  ggsave(file.path(fig_dir, paste0(name, ".png")), plot = plot,
         width = w, height = height, units = "in", dpi = dpi,
         device = png_device, bg = "white")

  invisible(file.path(fig_dir, paste0(name, ".pdf")))
}

# ------------------------------------------------
# Save helper for base R graphics (for example rpart.plot trees)
#   draw: a function that draws the plot
#   Writes Figures/<name>.pdf and Figures/<name>.png
# ------------------------------------------------
save_book_base <- function(draw, name, width = "narrow", height = 2.4,
                           dpi = 350) {
  dir.create(fig_dir, showWarnings = FALSE, recursive = TRUE)
  w <- if (is.character(width)) book_width[[width]] else width

  base_par <- function() {
    par(family = book_font, col = book_cols[["ink"]], mar = c(0.5, 0.5, 0.5, 0.5))
  }

  cairo_pdf(file.path(fig_dir, paste0(name, ".pdf")), width = w, height = height,
            family = book_font)
  base_par(); draw(); dev.off()

  if (requireNamespace("ragg", quietly = TRUE)) {
    ragg::agg_png(file.path(fig_dir, paste0(name, ".png")), width = w,
                  height = height, units = "in", res = dpi, background = "white")
  } else {
    png(file.path(fig_dir, paste0(name, ".png")), width = w, height = height,
        units = "in", res = dpi, type = "cairo", bg = "white")
  }
  base_par(); draw(); dev.off()

  invisible(file.path(fig_dir, paste0(name, ".pdf")))
}
