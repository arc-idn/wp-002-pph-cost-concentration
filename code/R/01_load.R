## Step 1 of the paper: load the summary tables that the cost engine wrote.
## The tables sit beside the paper in the analysis folder, and inside engine/ when the paper is read from a
## Research Hub card. The working bundle also holds the row-level admission table (a person identifier, a household
## identifier and an exact date of birth); that table is never read here and is dropped on load.
suppressPackageStartupMessages({
  for (p in c("bit64","data.table","dplyr","tidyr","stringr","forcats","ggplot2","scales","patchwork","ggrepel","gt","writexl","svglite","jsonlite"))
    library(p, character.only = TRUE)
})
BUNDLE <- local({
  cands <- c("pph_cost_aggregates.rds", file.path("engine", "pph_cost_aggregates_card.rds"),
             "pph_cost_aggregates_card.rds", file.path("engine", "pph_cost_aggregates.rds"))
  hit <- cands[file.exists(cands)]
  if (!length(hit)) stop("no aggregate bundle found")
  hit[1]
})
BUNDLE_MD5 <- tryCatch(unname(tools::md5sum(BUNDLE)), error = function(e) "na")
A <- readRDS(BUNDLE)
A$epi <- NULL
fix64 <- function(x) {
  if (is.data.frame(x)) { x[] <- lapply(x, function(c) if (inherits(c, "integer64")) as.numeric(c) else c); x }
  else if (is.list(x)) lapply(x, fix64)
  else if (inherits(x, "integer64")) as.numeric(x) else x
}
A <- fix64(A)
hl <- A$hl
OUT_DIR <- "outputs"; if (!dir.exists(OUT_DIR)) dir.create(OUT_DIR)
DEPTH <- if (dir.exists("depth")) "depth" else file.path("engine", "depth")
## Category labels arrive from the claims data in Indonesian or with hyphen-like dashes. Translate once, here.
ID2EN <- c("Laki-laki" = "Male", "Perempuan" = "Female", "Pemerintah" = "Government", "Swasta" = "Private",
           "Kelas I" = "Class I", "Kelas II" = "Class II", "Kelas III" = "Class III",
           "PBPU (mandiri)" = "PBPU, self-paying", "Bukan Pekerja" = "Non-worker", "PPU" = "PPU, salaried",
           "PBI APBN" = "PBI, national budget", "PBI APBD" = "PBI, provincial budget", "Missing" = "Not recorded")
relab <- function(x) {
  if (is.data.frame(x)) {
    x <- as.data.table(x)
    for (j in names(x)) if (is.character(x[[j]]) || is.factor(x[[j]])) {
      v <- as.character(x[[j]]); v <- ifelse(v %in% names(ID2EN), unname(ID2EN[v]), v)
      v <- gsub("[\u2013\u2014]", "-", v); v[!is.na(v) & v == ""] <- "Not recorded"
      set(x, NULL, j, v)
    }
    x
  } else x
}
A <- lapply(A, relab)
dp <- function(n) relab(read.csv(file.path(DEPTH, paste0(n, ".csv")), stringsAsFactors = FALSE))
DN  <- jsonlite::fromJSON(file.path(DEPTH, "_depth_numbers.json"))
DN2 <- jsonlite::fromJSON(file.path(DEPTH, "_depth2_numbers.json"))
XL <- list()
