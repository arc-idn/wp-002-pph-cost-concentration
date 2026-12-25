# Shared figure and table helper of the ARC Institute (Open Sans, centre colours, composed figures).

suppressPackageStartupMessages({ library(ggplot2); library(patchwork) })

ARC_COLLAGE_W_MM <- 180
.arc_mm <- function(mm) mm / 25.4

arc_panel_is_wide <- function(p) {
  if (any(vapply(p$layers, function(l) inherits(l$geom, "GeomSf"), logical(1)))) return(TRUE)
  b <- tryCatch(ggplot_build(p), error = function(e) NULL)
  if (is.null(b)) return(FALSE)
  x <- unlist(lapply(b$data, function(d) d$x), use.names = FALSE)
  if (is.null(x)) return(FALSE)
  length(unique(x[is.finite(x)])) > 8
}
arc_panel_is_map <- function(p) any(vapply(p$layers, function(l) inherits(l$geom, "GeomSf"), logical(1)))

arc_collage_layout <- function(panels, wide = NULL) {
  n <- length(panels)
  if (n < 1) stop("arc_collage: no panel")
  if (n > 6) stop("arc_collage: more than 6 panels; split the question into two figures or move panels to the supplement")
  w <- if (is.null(wide)) vapply(panels, arc_panel_is_wide, logical(1)) else seq_len(n) %in% wide
  if (n == 1) return(list(design = NULL, ncol = 1, h = if (arc_panel_is_map(panels[[1]])) 150 else 120, letters = FALSE))
  if (n == 2) return(if (any(w)) list(design = "A\nB", h = 160, letters = TRUE) else list(design = "AB", h = 85, letters = TRUE))
  if (n == 3) return(if (any(w)) list(design = "AA\nBC", h = 170, letters = TRUE) else list(design = "ABC", h = 75, letters = TRUE))
  if (n == 4) return(list(design = "AB\nCD", h = 150, letters = TRUE))
  if (n == 5) return(list(design = "AA\nBC\nDE", h = 215, letters = TRUE))
  list(design = "AB\nCD\nEF", h = 215, letters = TRUE)
}

arc_as_panel <- function(expr, ts = 2.6) {
  op <- options(arc.base = 8, arc.ts = ts, arc.wrap = 18)
  on.exit(options(op))
  force(expr)
}

.arc_panel_head <- function(p, letter, heading) {
  ttl <- trimws(paste0(if (nzchar(letter)) paste0(letter, "   ") else "", heading %||% ""))
  p + labs(title = if (nzchar(ttl)) ttl else NULL) +
    theme(plot.title = element_text(family = "Open Sans", face = "bold", colour = "#002147", size = 8.5, hjust = 0, margin = margin(b = 4)),
          plot.title.position = "plot", plot.margin = margin(4, 10, 6, 4),
          axis.text = element_text(size = 8), axis.title = element_text(size = 8),
          legend.text = element_text(size = 8), legend.title = element_text(size = 8),
          axis.line = element_line(colour = "black", linewidth = 0.4))
}
`%||%` <- function(a, b) if (is.null(a)) b else a

.arc_same_legend <- function(panels) {
  keys <- vapply(panels, function(p) {
    b <- tryCatch(ggplot_build(p), error = function(e) NULL)
    if (is.null(b)) return(NA_character_)
    sc <- b$plot$scales$scales
    paste(vapply(sc, function(s) if (inherits(s, c("ScaleDiscrete")) && any(s$aesthetics %in% c("fill", "colour")))
      paste(s$aesthetics[1], paste(s$get_limits(), collapse = "|")) else "", character(1)), collapse = ";")
  }, character(1))
  length(unique(keys)) == 1 && !is.na(keys[1]) && nzchar(gsub(";", "", keys[1]))
}

arc_collage <- function(panels, titles = NULL, name = NULL, wide = NULL, dir = "figures/collage", dpi = 300,
                        formats = c("png", "svg")) {
  if (inherits(panels, "ggplot")) panels <- list(panels)
  lay <- arc_collage_layout(panels, wide)
  n <- length(panels)
  if (!is.null(titles) && length(titles) != n) stop("arc_collage: one title per panel")
  lets <- if (lay$letters) LETTERS[seq_len(n)] else rep("", n)
  ps <- Map(.arc_panel_head, panels, lets, if (is.null(titles)) rep("", n) else titles)
  shared <- n > 1 && .arc_same_legend(panels)
  pw <- if (n == 1) ps[[1]] else wrap_plots(ps, design = lay$design)
  if (shared) pw <- pw + plot_layout(guides = "collect") & theme(legend.position = "bottom")
  attr(pw, "arc_size_mm") <- c(w = ARC_COLLAGE_W_MM, h = lay$h)
  if (is.null(name)) {
    name <- if (requireNamespace("knitr", quietly = TRUE)) knitr::opts_current$get("label") %||% "collage" else "collage"
  }
  in_knit <- requireNamespace("knitr", quietly = TRUE) && isTRUE(getOption("knitr.in.progress"))
  if (!in_knit) return(pw)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  paths <- character(0)
  for (fm in formats) {
    pth <- file.path(dir, paste0(name, ".", fm))
    ggsave(pth, pw, width = ARC_COLLAGE_W_MM, height = lay$h, units = "mm", dpi = dpi, bg = "white")
    paths <- c(paths, pth)
  }
  knitr::include_graphics(paths[1])
}
