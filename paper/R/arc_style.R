# Shared figure and table helper of the ARC Institute (Open Sans, centre colours, composed figures).

ARC_THEMES <- list(
  navy   = c(theme = "#1E3A5F", theme_dk = "#12263F", tint = "#7FA8C9"),
  maroon = c(theme = "#6E1A34", theme_dk = "#3A0C1C", tint = "#C4899C"),
  teal   = c(theme = "#1F5E6B", theme_dk = "#0C3038", tint = "#7FB6BF"),
  ochre  = c(theme = "#8F6418", theme_dk = "#4E360C", tint = "#D9B26A"),
  `global-ltc` = c(theme = "#14213D", theme_dk = "#0B1220", tint = "#7F93AB")
)
ARC_CENTRE_THEME <- c(HSS = "navy", NCD = "navy", CRS = "navy", HFN = "maroon", MNC = "maroon",
                      INF = "teal", GSC = "teal", AGE = "global-ltc", MNT = "ochre")
arc_theme_for <- function(code) ARC_THEMES[[ARC_CENTRE_THEME[[substr(toupper(code), 1, 3)]] %||% "navy"]]
`%||%` <- function(a, b) if (is.null(a) || is.na(a)) b else a

ARC_INK <- "#1D2B36"
ARC_MUTED <- "#6b7280"
ARC_GOLD <- "#C9A04F"
ARC_RUST <- "#c06a3d"
ARC_DEEP <- "#8f3b17"
ARC_RAMP <- c("#8f3b17", "#c06a3d", "#e2b394", "#eceff1", "#a9c3dc", "#5f8fbf", "#1E3A5F")
ARC_HEAT <- c("#eef3f8", "#d2e0ee", "#a9c3dc", "#7fa1c6", "#4a74a3", "#1E3A5F")

ARC_FIX <- c(teal = "#3d7f86", gold = "#C9A04F", rust = "#8f3b17", purple = "#6b5b95", green = "#5b8a5a",
             orange = "#c06a3d", grey = "#6b7280", navy = "#1E3A5F")
.arc_lead <- list(navy = c("#1E3A5F", "#7FA8C9", "gold", "teal", "gold"), maroon = c("#6E1A34", "#C4899C", "gold", "teal", "gold"),
                  teal = c("#1F5E6B", "#7FB6BF", "gold", "navy", "gold"), ochre = c("#8F6418", "#D9B26A", "navy", "teal", "navy"),
                  `global-ltc` = c("#14213D", "#7F93AB", "teal", "teal", "gold"))
.arc_fix_theme <- list(`global-ltc` = c(teal = "#1878A5", gold = "#5B6E85", rust = "#A23B4E", purple = "#3A3D42",
                                        green = "#6E7F35", orange = "#8D9197", grey = "#6b7280", navy = "#4F6683"))
.arc_seq <- list(navy = c("#EEF3F8", "#D2E0EE", "#A9C3DC", "#7FA1C6", "#4A74A3", "#1E3A5F", "#12263F"),
                 maroon = c("#F7EEF1", "#EBD5DC", "#D9AEBB", "#C4899C", "#9A4E66", "#6E1A34", "#3A0C1C"),
                 teal = c("#EEF6F7", "#D6E9EC", "#AED3D9", "#7FB6BF", "#4A8C99", "#1F5E6B", "#0C3038"),
                 ochre = c("#FBF5EA", "#F1E3C6", "#E3C890", "#D9B26A", "#B48A3A", "#8F6418", "#4E360C"),
                 `global-ltc` = c("#F1F3F6", "#DCE2E9", "#C5CED8", "#8FA0B5", "#4F6683", "#14213D", "#0B1220"))
.arc_div <- list(navy = c("#8F3B17", "#C06A3D", "#E2B394", "#ECEFF1", "#A9C3DC", "#5F8FBF", "#1E3A5F"),
                 maroon = c("#2F3B47", "#5B6B7A", "#AEB8C2", "#ECEFF1", "#D9AEBB", "#A05A72", "#6E1A34"),
                 teal = c("#8F3B17", "#C06A3D", "#E2B394", "#ECEFF1", "#AED3D9", "#4A8C99", "#1F5E6B"),
                 ochre = c("#2F3B47", "#5B6B7A", "#AEB8C2", "#ECEFF1", "#E3C890", "#B48A3A", "#8F6418"),
                 `global-ltc` = c("#5C6066", "#8D9197", "#C4C7CB", "#ECEFF1", "#B9C8DA", "#6F8DB0", "#14213D"))
ARC_PALETTES <- lapply(setNames(names(.arc_lead), names(.arc_lead)), function(k) {
  l <- .arc_lead[[k]]
  fx <- ARC_FIX; if (!is.null(.arc_fix_theme[[k]])) fx[names(.arc_fix_theme[[k]])] <- .arc_fix_theme[[k]]
  list(lead = l[[1]], tint = l[[2]], accent = unname(fx[l[[3]]]),
       cat = unname(c(l[[1]], l[[2]], fx[c(l[[4]], l[[5]], "rust", "purple", "green", "orange", "grey")])),
       sev = unname(fx[c("teal", "gold", "rust")]), age = unname(fx[c("teal", "green", "gold", "orange", "rust")]),
       seq = .arc_seq[[k]], div = .arc_div[[k]])
})
arc_palette <- function(code, type = "cat") {
  key <- if (code %in% names(ARC_PALETTES)) code else (ARC_CENTRE_THEME[[substr(toupper(code), 1, 3)]] %||% "navy")
  ARC_PALETTES[[key]][[type]]
}
scale_colour_arc <- function(code, ...) ggplot2::scale_colour_manual(values = arc_palette(code, "cat"), ...)
scale_fill_arc   <- function(code, ...) ggplot2::scale_fill_manual(values = arc_palette(code, "cat"), ...)
scale_fill_arc_c <- function(code, type = "seq", ...) ggplot2::scale_fill_gradientn(colours = arc_palette(code, type), ...)
scale_colour_arc_c <- function(code, type = "seq", ...) ggplot2::scale_colour_gradientn(colours = arc_palette(code, type), ...)

ARC_FONT <- local({
  dirs <- c("style/fonts", "fonts")
  d <- dirs[file.exists(file.path(dirs, "OpenSans-Regular.ttf"))][1]
  if (!is.na(d) && requireNamespace("systemfonts", quietly = TRUE) &&
      !"Open Sans" %in% c(systemfonts::system_fonts()$family, systemfonts::registry_fonts()$family))
    systemfonts::register_font("Open Sans", plain = file.path(d, "OpenSans-Regular.ttf"), bold = file.path(d, "OpenSans-Bold.ttf"),
                               italic = file.path(d, "OpenSans-Italic.ttf"), bolditalic = file.path(d, "OpenSans-BoldItalic.ttf"))
  "Open Sans"
})
for (g in c("text", "label")) ggplot2::update_geom_defaults(g, list(family = ARC_FONT))
if (requireNamespace("ggrepel", quietly = TRUE))
  for (g in list(ggrepel::GeomTextRepel, ggrepel::GeomLabelRepel)) ggplot2::update_geom_defaults(g, list(family = ARC_FONT))

theme_arc <- function(b = 12) {
  ggplot2::theme_classic(base_size = b, base_family = ARC_FONT) + ggplot2::theme(
    plot.title = ggplot2::element_text(colour = ARC_INK, face = "bold", size = b + 1, margin = ggplot2::margin(b = 4)),
    plot.subtitle = ggplot2::element_text(colour = ARC_MUTED, size = b - 0.5, lineheight = 1.25, margin = ggplot2::margin(b = 6)),
    plot.caption = ggplot2::element_text(colour = ARC_MUTED, size = b - 2.5, hjust = 0, lineheight = 1.2),
    plot.title.position = "plot", plot.caption.position = "plot",
    plot.background = ggplot2::element_rect(fill = "white", colour = NA),
    panel.background = ggplot2::element_rect(fill = "white", colour = NA),
    axis.line = ggplot2::element_line(colour = "black", linewidth = 0.35),
    axis.ticks = ggplot2::element_line(colour = "black", linewidth = 0.3),
    axis.text = ggplot2::element_text(colour = "black", size = b - 1),
    axis.title = ggplot2::element_text(colour = "black", size = b - 0.5),
    legend.position = "bottom", legend.direction = "horizontal", legend.box = "horizontal",
    legend.key.height = ggplot2::unit(0.6, "lines"), legend.key.width = ggplot2::unit(1.6, "lines"), legend.text = ggplot2::element_text(size = b - 1),
    legend.title = ggplot2::element_text(size = b - 1),
    strip.background = ggplot2::element_rect(fill = "#eef3f5", colour = NA),
    strip.text = ggplot2::element_text(colour = ARC_INK, face = "bold", size = b - 0.5),
    plot.margin = ggplot2::margin(6, 18, 6, 6)
  )
}

gt_arc <- function(g) {
  g |>
    gt::tab_options(
      table.font.names = c("Open Sans", "sans-serif"), table.font.size = gt::px(12),
      table.font.color = ARC_INK, table.width = gt::pct(100),
      table.border.top.style = "none", table.border.bottom.color = "#bfccd4",
      heading.align = "left", heading.background.color = "white", heading.title.font.size = gt::px(13.3),
      heading.subtitle.font.size = gt::px(12), heading.border.bottom.style = "none",
      column_labels.background.color = ARC_INK, column_labels.font.weight = "bold",
      column_labels.font.size = gt::px(12), column_labels.border.top.style = "none",
      column_labels.border.bottom.color = ARC_INK,
      row.striping.include_table_body = TRUE, row.striping.background_color = "#f7f8fa",
      table_body.hlines.color = "#e3e6eb", table_body.border.top.color = ARC_INK,
      data_row.padding = gt::px(4), source_notes.font.size = gt::px(11.3), footnotes.font.size = gt::px(11.3)
    ) |>
    gt::tab_style(style = gt::cell_text(color = "white", weight = "bold"),
                  locations = gt::cells_column_labels(gt::everything()))
}

arc_fig_width <- function(max_in = 8) {
  knitr::opts_hooks$set(fig.width = function(options) {
    if (options$fig.width > max_in) {
      options$fig.height <- options$fig.height * max_in / options$fig.width
      options$fig.width <- max_in
    }
    options
  })
}

arc_wrap_labels <- function(p) {
  if (inherits(p, "patchwork")) return(p)
  w_in <- knitr::opts_current$get("fig.width") %||% 9
  labs <- tryCatch(ggplot2::get_labs(p), error = function(e) p$labels)
  size_of <- function(el) tryCatch(ggplot2::calc_element(el, ggplot2::theme_get() + p$theme)$size, error = function(e) 10)
  fit <- function(x, el) {
    if (!is.character(x) || length(x) != 1 || grepl("\n", x, fixed = TRUE)) return(x)
    n <- floor(w_in * 72 / (size_of(el) * 0.55))
    if (nchar(x) <= n) x else paste(strwrap(x, n), collapse = "\n")
  }
  new <- list(title = fit(labs$title, "plot.title"), subtitle = fit(labs$subtitle, "plot.subtitle"),
              caption = fit(labs$caption, "plot.caption"))
  new <- new[!vapply(new, is.null, logical(1))]
  if (length(new)) p + do.call(ggplot2::labs, new) else p
}
registerS3method("knit_print", "ggplot", function(x, ...) {
  print(arc_wrap_labels(x))
  invisible()
}, envir = asNamespace("knitr"))

ARC_SITE <- c(oxford = "#002147", ink = "#162230", muted = "#5f6a77", line = "#d8ded8", grid = "#e6eae8")
ARC_SITE_CENTRE <- c(CRS = "#4b5d73", HSS = "#0d8a9b", HFN = "#b18421", NCD = "#b85742", MNC = "#6e5aa8",
                     INF = "#008c63", GSC = "#1f5fa8", MNT = "#8a3b6e",
                     AGE = "#1878A5")
ARC_TONES <- list(
  hss = c("#0B4F5C", "#14808A", "#7CC4BD", "#E8F3F1", "#B5441A", "#DA7933", "#F9E3DA", "#FCEBDD", "#A15A26", "#D8D2C4", "#F5F2EA", "#F2B84B", "#FDF1D6", "#5B7083"),
  ncd = c("#002147", "#2A5C92", "#8FB3D9", "#E6EDF5", "#8F6418", "#B28D40", "#F1E4C6", "#FAF3E2", "#84682F", "#CBD2DA", "#F1F3F6", "#E8C36A", "#FCF4DF", "#5F6A77"),
  hfn = c("#4A1024", "#8A2846", "#D9A3B3", "#F7ECEF", "#1F4A7A", "#CB7F34", "#E3ECF5", "#FBEEDF", "#965E26", "#D8D2C4", "#F5F2EA", "#F2B84B", "#FDF1D6", "#6B6670"),
  inf = c("#0C3038", "#1F5E6B", "#8FC1C9", "#E8F1F3", "#A63A50", "#BF8420", "#F7E6EB", "#FBF1DC", "#8D6218", "#D0D6D8", "#F2F5F5", "#F2C25B", "#FDF3DA", "#566B70"),
  crs = c("#0B2447", "#1F4A7A", "#8DB4D6", "#E9EFF6", "#B5441A", "#DA7933", "#F9E3DA", "#FCEBDD", "#A15A26", "#D8D2C4", "#F5F2EA", "#F2B84B", "#FDF1D6", "#566B7D"),
  age = c("#14213D", "#31486D", "#A3B3C6", "#EEF1F5", "#A23B4E", "#2B8CC2", "#F6E4E7", "#E0EEF6", "#206890", "#CDD5DE", "#F3F5F8", "#9CD0E6", "#EAF5FA", "#5B6E85"),
  mnt = c("#201355", "#4F4789", "#ACA5D6", "#EEEDF6", "#B03A4B", "#D57B4F", "#F7E3E6", "#FBEADF", "#9E5B3A", "#D8D2C4", "#F5F2EA", "#F3C558", "#FDF3DA", "#64607A"),
  free = c("#4E360C", "#8F6418", "#DDBB77", "#FAF3E4", "#1F4A7A", "#4A7DAE", "#E3ECF5", "#E8F1F8", "#375C81", "#CDD3DA", "#F2F4F6", "#F6D27A", "#FEF6DF", "#6B675C"))
ARC_TONES <- lapply(ARC_TONES, stats::setNames, c("a1", "a2", "a3", "a4", "b1", "b2", "b3", "b4", "b5", "c1", "c2", "c3", "c4", "s"))
ARC_TONE_OF <- c(HSS = "hss", NCD = "ncd", HFN = "hfn", MNC = "hfn", INF = "inf", GSC = "inf", CRS = "crs", AGE = "age", MNT = "mnt")
ARC_JOBS <- list(two = c("a2", "b2"), types = c("a2", "a3", "c1", "b1"), classes = c("b1", "b2", "a2"), added = c("a1", "b2"),
                 steps = c("a1", "a2", "a3"), rest = c("a2", "s"), series = c("a2", "b2", "a3", "s", "a1", "b1"))
.arc_centre <- function(code) {
  k <- unname(ARC_TONE_OF[substr(toupper(code), 1, 3)])
  if (identical(getOption("arc.colours", "centre"), "centre") && !is.na(k)) ARC_TONES[[k]] else NULL
}
arc_tones <- function(code, free = FALSE) if (free) ARC_TONES[["free"]] else ARC_TONES[[unname(ARC_TONE_OF[substr(toupper(code), 1, 3)])]]
arc_job <- function(code, name) unname(arc_tones(code)[ARC_JOBS[[name]]])
arc_focus <- function(code) if (!is.null(t <- .arc_centre(code))) t[["b2"]] else unname(ARC_SITE_CENTRE[substr(toupper(code), 1, 3)]) %||% ARC_SITE[["oxford"]]
arc_data <- function(code) if (!is.null(t <- .arc_centre(code))) t[["a2"]] else ARC_SITE[["oxford"]]
.arc_mix <- function(a, b, t) grDevices::colorRampPalette(c(a, b))(101)[round(t * 100) + 1]
arc_site_cat <- function(code) if (!is.null(.arc_centre(code))) arc_job(code, "series") else c(ARC_SITE[["oxford"]], arc_focus(code), .arc_mix(ARC_SITE[["oxford"]], "#FFFFFF", 0.55),
                                 .arc_mix(arc_focus(code), "#FFFFFF", 0.5), "#8a929b")
scale_colour_focus <- function(code, ...) ggplot2::scale_colour_manual(
  values = c(`FALSE` = arc_data(code), `TRUE` = arc_focus(code)), guide = "none", ...)
scale_fill_focus <- function(code, ...) ggplot2::scale_fill_manual(
  values = c(`FALSE` = arc_data(code), `TRUE` = arc_focus(code)), guide = "none", ...)
scale_colour_site <- function(code, ...) ggplot2::scale_colour_manual(values = arc_site_cat(code), ...)
scale_fill_site <- function(code, ...) ggplot2::scale_fill_manual(values = arc_site_cat(code), ...)
ARC_SHAPE <- 15

theme_arc_figure <- function(b = 12, grid = c("y", "x", "none")) {
  grid <- match.arg(grid)
  g <- ggplot2::element_line(colour = ARC_SITE[["grid"]], linewidth = 0.4)
  ggplot2::theme_minimal(base_size = b, base_family = ARC_FONT) %+replace% ggplot2::theme(
    text = ggplot2::element_text(colour = ARC_SITE[["ink"]], family = ARC_FONT, size = b, face = "plain",
                                 hjust = 0.5, vjust = 0.5, angle = 0, lineheight = 0.9, margin = ggplot2::margin(), debug = FALSE),
    plot.background = ggplot2::element_rect(fill = "white", colour = NA),
    axis.line = ggplot2::element_line(colour = "black", linewidth = 0.45),
    axis.ticks = ggplot2::element_line(colour = "black", linewidth = 0.4),
    axis.ticks.length = ggplot2::unit(3, "pt"),
    axis.text = ggplot2::element_text(colour = ARC_SITE[["ink"]], size = max(0.85 * b, 7)),
    axis.title = ggplot2::element_text(colour = ARC_SITE[["muted"]], size = max(0.85 * b, 7)),
    axis.title.y = ggplot2::element_text(colour = ARC_SITE[["muted"]], size = max(0.85 * b, 7), angle = 90,
                                         margin = ggplot2::margin(r = 6)),
    axis.title.x = ggplot2::element_text(colour = ARC_SITE[["muted"]], size = max(0.85 * b, 7), margin = ggplot2::margin(t = 6)),
    panel.grid.minor = ggplot2::element_blank(),
    panel.grid.major.x = if (grid == "x") g else ggplot2::element_blank(),
    panel.grid.major.y = if (grid == "y") g else ggplot2::element_blank(),
    strip.text = ggplot2::element_text(family = ARC_FONT, face = "bold", colour = ARC_SITE[["oxford"]],
                                       size = ggplot2::rel(0.95), hjust = 0, margin = ggplot2::margin(t = 2, b = 4)),
    plot.tag = ggplot2::element_text(family = ARC_FONT, face = "bold", colour = ARC_SITE[["oxford"]], size = ggplot2::rel(1.2)),
    plot.title = ggplot2::element_text(family = ARC_FONT, face = "bold", colour = ARC_SITE[["oxford"]], hjust = 0,
                                       margin = ggplot2::margin(b = 4)),
    plot.title.position = "plot",
    legend.position = "top", legend.justification = "left", legend.title = ggplot2::element_blank(),
    legend.key.size = ggplot2::unit(9, "pt"), legend.text = ggplot2::element_text(size = max(0.85 * b, 7)),
    plot.margin = ggplot2::margin(8, 14, 6, 6))
}

arc_ref_line <- function(value, label = NULL, axis = c("x", "y"), at = NULL, pos = -Inf, size = 3.4) {
  axis <- match.arg(axis)
  ln <- if (axis == "x") ggplot2::geom_vline(xintercept = value, colour = ARC_SITE[["ink"]], linewidth = 0.4, linetype = "33")
        else ggplot2::geom_hline(yintercept = value, colour = ARC_SITE[["ink"]], linewidth = 0.4, linetype = "33")
  if (is.null(label)) return(list(ln))
  d <- if (is.null(at)) data.frame(.v = value) else cbind(at, .v = value)
  d$.l <- label
  txt <- if (axis == "x")
    ggplot2::geom_text(data = d, ggplot2::aes(x = .data$.v, y = pos, label = .data$.l), inherit.aes = FALSE,
                       hjust = -0.06, vjust = if (pos < 0) -0.6 else 1.4, size = size, colour = ARC_SITE[["ink"]])
  else
    ggplot2::geom_text(data = d, ggplot2::aes(x = pos, y = .data$.v, label = .data$.l), inherit.aes = FALSE,
                       hjust = if (pos < 0) -0.05 else 1.05, vjust = -0.5, size = size, colour = ARC_SITE[["ink"]])
  list(ln, txt)
}
