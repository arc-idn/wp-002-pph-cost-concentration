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
DEF <- list(n_strata_prov = 35, thr_gini = 0.05, vol_filter = 50, max_rows = 5000, pct_cat = 90, n_spec = 14)
Dd <- function(key) N(DEF[[key]], if (DEF[[key]] %% 1 == 0) 0 else 2, "", key = paste("definition", key))
## Values from other published studies, quoted from their abstracts (checked 27 November 2026).
EXT <- list(purdy_n_acsc = 36, solikha_rate_per10k_2023 = 180.9, solikha_pph_million_2023 = 4.83, wammes_top10 = 68, wammes_top5 = 55, wammes_top1 = 24)
## Frequently used tables as data.tables.
ya <- as.data.table(A$yr_agg); sh <- as.data.table(A$share); gyr <- as.data.table(A$gini_yr); typ <- as.data.table(A$type_yr)
yv <- function(dt, col, yr) dt[[col]][dt$yr == yr]
sv <- dp("s_sensitivity"); gdc <- dp("g_decomp"); ss <- dp("d_shiftshare"); loo <- dp("f0_leave_one_out")
pcn <- dp("p_concentration"); t1y <- dp("t1_by_year"); lcost <- dp("b_los_cost"); sev <- dp("i_severity"); sevy <- dp("i_severity_yr")
kit <- dp("a_kitagawa_island"); rpc <- dp("r_prov_conc"); ocat <- dp("o_cat"); rsp <- dp("d_rank_spearman")

## Main and admission diagnosis side by side (A$cross, A$cross_adm, bundle B).
xc <- as.data.table(A$cross); xa <- as.data.table(A$cross_adm)
xv <- function(y, a, m, col = "cost_b") sum(xc[yr %in% y & adm_on == a & main_on == m][[col]])
xa[, kind := fcase(substr(adm_code, 1, 1) == "R", "symptom", substr(adm_code, 1, 1) == "Z", "contact", default = "disease")]
xk <- function(y, k, col = "cost_b") 100 * sum(xa[yr %in% y & kind %in% k][[col]]) / sum(xa[yr %in% y][[col]])
hb <- B$hl; shb <- as.data.table(B$share)
