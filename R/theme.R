# Shared palette and ggplot theme.
#
# Mark colours are kept separate from text colours: PAL$accent_text is tuned for
# reading against the page background, while PAL$accent_mark and the diverging
# pair are tuned for plotted marks against the chart surface. The mark colours
# below pass the lightness-band, chroma, CVD-separation, normal-vision and
# contrast checks against PAL$surface -- re-run the palette validator before
# changing them.

PAL <- list(
  bg          = "#0d1117",  # page background
  surface     = "#161b22",  # card / chart surface
  border      = "#30363d",
  grid        = "#21262d",
  ink         = "#e6edf3",  # primary text
  ink_muted   = "#8b949e",  # secondary text
  ink_dim     = "#c9d1d9",
  accent_text = "#58a6ff",  # links, headings
  accent_mark = "#388bfd",  # regression line, highlighted bars
  # Context marks. The grid colour is only 1.14:1 against the surface, far too
  # faint to carry a bar; this clears 3:1.
  neutral_mark = "#6e7681",
  over        = "#388bfd",  # performed above what payroll predicted
  under       = "#db6d28",  # performed below
  danger      = "#f85149"
)

#' ggplot theme matching the app's dark surface.
#'
#' Chart text is sized here rather than in CSS -- plots render to a raster, so
#' the stylesheet cannot reach inside them. These sizes are set to read at the
#' same weight as the surrounding page.
theme_mlb <- function(base_size = 15) {
  ggplot2::theme_minimal(base_size = base_size, base_family = "mono") +
    ggplot2::theme(
      plot.background   = ggplot2::element_rect(fill = PAL$surface, color = NA),
      panel.background  = ggplot2::element_rect(fill = PAL$surface, color = NA),
      panel.grid.major  = ggplot2::element_line(color = PAL$grid,
                                                linewidth = 0.5),
      panel.grid.minor  = ggplot2::element_blank(),
      axis.text         = ggplot2::element_text(color = PAL$ink_muted,
                                                size = 13),
      axis.title        = ggplot2::element_text(color = PAL$ink_dim, size = 16),
      plot.title        = ggplot2::element_text(color = PAL$ink, size = 18,
                                                face = "bold"),
      plot.subtitle     = ggplot2::element_text(color = PAL$ink_muted,
                                                size = 13),
      plot.caption      = ggplot2::element_text(color = PAL$ink_muted,
                                                size = 12, hjust = 0),
      legend.background = ggplot2::element_rect(fill = PAL$surface, color = NA),
      legend.text       = ggplot2::element_text(color = PAL$ink_muted),
      legend.title      = ggplot2::element_text(color = PAL$ink_dim),
      plot.margin       = ggplot2::margin(16, 20, 16, 20)
    )
}

#' A centred message drawn on the chart surface, for empty and error states.
#'
#' Returning a real ggplot keeps the surface and typography consistent instead
#' of dropping to a bare base-R plot when something goes wrong.
message_plot <- function(msg, color = PAL$ink_muted) {
  ggplot2::ggplot() +
    ggplot2::annotate("text", x = 0, y = 0, label = msg, color = color,
                      size = 5.2, family = "mono", lineheight = 1.4) +
    ggplot2::theme_void(base_family = "mono") +
    ggplot2::theme(
      plot.background  = ggplot2::element_rect(fill = PAL$surface, color = NA),
      panel.background = ggplot2::element_rect(fill = PAL$surface, color = NA)
    )
}
