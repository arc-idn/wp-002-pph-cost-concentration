## Step 2: chart and table style on the Health Financing palette, and helper formats for tables.
source("R/arc_style.R")
# The palette of the centre : maroon carries the data, orange the finding, navy the second subject, sand and grey the rest.
TN <- arc_tones("HFN-C-05")
LEAD <- TN[["a2"]]; TINT <- TN[["a3"]]; TEALC <- TN[["b1"]]; GOLD <- TN[["b2"]]; RUST <- TN[["b2"]]; PURPLE <- TN[["a1"]]; GREEN <- TN[["c3"]]; ORANGE <- TN[["s"]]; GREY <- TN[["c1"]]
PAL <- c(LEAD, TINT, TEALC, GOLD, TN[["b5"]], PURPLE, GREEN, ORANGE, GREY)   # nine different colours for a chart with many lines
# Names used by the exhibit code: NAVY = data, BLUE = second subject, TEAL = soft data colour, AMBER and RED = finding.
NAVY <- LEAD; BLUE <- TEALC; TEAL <- TINT; AMBER <- GOLD; RED <- RUST
COLS6 <- c(LEAD, TEALC, GOLD, RUST, PURPLE, GREEN); COLS9 <- unname(PAL)
TYPE_COLS <- c("Acute" = TEALC, "Chronic" = LEAD, "Vaccine-preventable" = GOLD, "Other" = GREY)
th <- function(b = 10, legend = "bottom") theme_arc(b) + ggplot2::theme(legend.position = legend)
rb  <- function(x, d = 1) formatC(x, format = "f", big.mark = ",", digits = d)
ri  <- function(x) formatC(round(x), format = "d", big.mark = ",")
pct <- function(x, d = 1) paste0(formatC(x, format = "f", digits = d), "%")
addXL <- function(name, df) { XL[[name]] <<- as.data.frame(df); invisible(NULL) }
tbl <- function(df) {
  df <- as.data.frame(df)
  df[] <- lapply(df, function(x) if (is.character(x)) sub("^\\s*NA%?\\s*$", "", x) else x)
  gt_arc(gt::gt(df)) |> gt::sub_missing(missing_text = "")
}
yrlab <- function(x) sprintf("%02d", x %% 100)
knitr::opts_chunk$set(dev = "svglite", dev.args = list(system_fonts = list(sans = "Open Sans", serif = "Open Sans")), fig.ext = "svg", fig.align = "center", out.width = "100%")
options(scipen = 999, OutDec = ".")

# Open Sans in every SVG figure: ggsave() writes an
# .svg through svglite with the generic families mapped to Open Sans.
ggsave <- function(filename, ..., device = NULL) {
  if (is.null(device) && grepl("\\.svg$", filename))
    device <- function(filename, ...) svglite::svglite(filename, ..., system_fonts = list(sans = "Open Sans", serif = "Open Sans"))
  ggplot2::ggsave(filename, ..., device = device)
}
