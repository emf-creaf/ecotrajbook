# Sourced at the start of every chapter (see before_chapter_script in _bookdown.yml)
knitr::opts_chunk$set(
  echo = FALSE, message = FALSE, warning = FALSE,
  fig.align = "center", fig.pos = "H", out.width = "100%", dpi = 200
)

# Marks a figure panel that still has to be drawn. Replace the call by the path
# of an image file once the panel is available.
placeholder <- function(text) structure(text, class = "eta_placeholder")

# Draws PNG files and/or placeholders side by side, labelled a), b), c)...
eta_panels <- function(..., nrow = 1, labels = TRUE) {
  panels <- list(...)
  op <- par(mfrow = c(nrow, ceiling(length(panels)/nrow)), mar = c(0.3, 0.3, if (labels) 1.8 else 0.3, 0.3))
  on.exit(par(op))
  for (i in seq_along(panels)) {
    p <- panels[[i]]
    plot.new()
    if (inherits(p, "eta_placeholder")) {
      plot.window(c(0, 1), c(0, 1), xaxs = "i", yaxs = "i")
      rect(0, 0, 1, 1, col = "grey93", border = "grey70", lty = 2)
      txt <- paste(strwrap(unclass(p), width = 30), collapse = "\n")
      text(0.5, 0.5, paste0(txt, "\n\n[panel to be added]"), col = "grey35")
    } else {
      img <- png::readPNG(p)
      plot.window(c(0, ncol(img)), c(0, nrow(img)), asp = 1, xaxs = "i", yaxs = "i")
      rasterImage(img, 0, 0, ncol(img), nrow(img))
    }
    if (labels) mtext(paste0(letters[i], ")"), side = 3, adj = 0, line = 0.3, font = 2)
  }
}
