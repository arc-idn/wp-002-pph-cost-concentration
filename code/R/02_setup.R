## Step 2: chart and table style on the Health Financing palette, and helper formats for tables.
source("R/arc_style.R")
PAL <- arc_palette("HFN-C-05", "cat")   # maroon, tint, teal, gold, rust, purple, green, orange, grey
LEAD <- unname(PAL[1]); TINT <- unname(PAL[2]); TEALC <- unname(PAL[3]); GOLD <- unname(PAL[4]); RUST <- unname(PAL[5])
PURPLE <- unname(PAL[6]); GREEN <- unname(PAL[7]); ORANGE <- unname(PAL[8]); GREY <- unname(PAL[9])
# Colour names used by the exhibit code: lead series maroon, second series teal, warm accents gold and rust.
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
knitr::opts_chunk$set(dev = "svglite", fig.ext = "svg", fig.align = "center", out.width = "100%")
options(scipen = 999, OutDec = ".")
