## Step 3: formats for the numbers printed in the text. Every value in the prose comes through N() (or P(), Ni()) from an
## analysis object, and each printed value is logged to outputs/narrative_numbers.csv by write_numbers().
number_log <- list()
N <- function(x, d = 1, suffix = "", key = deparse(substitute(x))) {
  stopifnot(length(x) == 1L, !is.na(x))
  out <- paste0(formatC(as.numeric(x), format = "f", digits = d, big.mark = ","), suffix)
  number_log[[length(number_log) + 1L]] <<- data.frame(expression = paste(key, collapse = " "), value = as.numeric(x), printed = out)
  out
}
P <- function(x, d = 1) N(x, d, "%", key = deparse(substitute(x)))
Ni <- function(x) N(x, 0, "", key = deparse(substitute(x)))
Y <- function(i) as.character(A$years[i])
write_numbers <- function() write.csv(unique(dplyr::bind_rows(number_log)), "outputs/narrative_numbers.csv", row.names = FALSE)
## Constants that restate definitions fixed in the engine (not results).
DEF <- list(n_strata_prov = 35, thr_gini = 0.05, vol_filter = 50, min_cell = 10, max_rows = 5000, pct_cat = 90, n_spec = 14)
Dd <- function(key) N(DEF[[key]], if (DEF[[key]] %% 1 == 0) 0 else 2, "", key = paste("definition", key))
## Values from other published studies, quoted from their abstracts (checked 27 November 2026).
EXT <- list(purdy_n_acsc = 36, solikha_rate_per10k_2023 = 180.9, solikha_pph_million_2023 = 4.83, wammes_top10 = 68, wammes_top5 = 55, wammes_top1 = 24)
## Counts of source rows with no admission diagnosis in 2015 and 2016, from the direct check of the source data recorded in the engine.
SRCCHK <- list(rows_2015 = 81431, rows_2016 = 102471)
## Frequently used tables as data.tables.
ya <- as.data.table(A$yr_agg); sh <- as.data.table(A$share); gyr <- as.data.table(A$gini_yr); typ <- as.data.table(A$type_yr)
yv <- function(dt, col, yr) dt[[col]][dt$yr == yr]
sv <- dp("s_sensitivity"); gdc <- dp("g_decomp"); ss <- dp("d_shiftshare"); loo <- dp("f0_leave_one_out")
pcn <- dp("p_concentration"); t1y <- dp("t1_by_year"); lcost <- dp("b_los_cost"); sev <- dp("i_severity"); sevy <- dp("i_severity_yr")
kit <- dp("a_kitagawa_island"); rpc <- dp("r_prov_conc"); ocat <- dp("o_cat"); rsp <- dp("d_rank_spearman")

## ---- Disclosure control (rule of 10): a count under 10 never reaches the text (R/sdc.R) ----
source(file.path("R", "sdc.R"))
