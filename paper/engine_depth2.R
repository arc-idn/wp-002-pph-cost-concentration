## Tables on where the concentration comes from: cohort
## characteristics, growth decomposition, Gini decomposition, sensitivity of the headline to
## twelve alternative specifications, provincial concentration, bed-day cost, an age-composition
## decomposition of the geographic gap, and severity.
##
## Reads the rows of single admissions from the closed folder ARC_LOCAL and writes aggregate tables only.
suppressPackageStartupMessages({library(data.table); library(jsonlite)}); setDTthreads(2)
A <- readRDS("pph_cost_aggregates.rds")
fix64 <- function(x){ if(is.data.frame(x)){ x[] <- lapply(x, function(c) if(inherits(c,"integer64")) as.numeric(c) else c); x }
  else if(is.list(x)) lapply(x, fix64) else if(inherits(x,"integer64")) as.numeric(x) else x }
A <- fix64(A)
LOCAL <- path.expand(Sys.getenv("ARC_LOCAL", "data_local"))
e <- as.data.table(fix64(readRDS(file.path(LOCAL, "epi_main.rds"))))   # rows of single admissions, closed folder
MINCELL <- 1            # small counts are printed as they are
D <- list()

gini_w <- function(x, w) { o <- order(x); x <- x[o]; w <- w[o]
  cw <- c(0, cumsum(w)/sum(w)); cx <- c(0, cumsum(x*w)/sum(x*w))
  1 - sum((cx[-1] + cx[-length(cx)]) * diff(cw)) }
topshare <- function(x, w, q) {                  # spending share of the costliest q of the weighted units, read on the Lorenz curve
  o <- order(x); x <- x[o]; w <- w[o]
  cw <- c(0, cumsum(w)/sum(w)); cx <- c(0, cumsum(x*w)/sum(x*w))
  1 - approx(cw, cx, xout = 1 - q, ties = "ordered")$y
}
supp <- function(dt, n_col = "n_raw") {            # blank every measure on a cell under MINCELL
  bad <- dt[[n_col]] < MINCELL
  num <- setdiff(names(dt)[vapply(dt, is.numeric, TRUE)], n_col)
  for (j in num) set(dt, which(bad), j, NA_real_)
  dt[, (n_col) := NULL][] }

TOT_C <- sum(e$cost_w); TOT_W <- sum(e$w)

## ---- T1. Cohort characteristics -------------------------------------------------------------
one_var <- function(var, label) {
  x <- e[!is.na(get(var)), .(n_raw = .N, epi_w = sum(w), cost_b = sum(cost_w)/1e9,
                             los_mean = weighted.mean(los, w), cfr = 100*weighted.mean(died, w)),
         by = .(level = as.character(get(var)))]
  x[, `:=`(variable = label, pct_epi = 100*epi_w/TOT_W, pct_cost = 100*cost_b*1e9/TOT_C,
           cost_per_epi = cost_b*1e9/epi_w/1e6)]
  supp(x)[order(-pct_cost)] }
D$t1_characteristics <- rbindlist(list(
  one_var("agegrp","Age group"), one_var("sex_lab","Sex"), one_var("seg_lab","Membership segment"),
  one_var("pbi","Subsidy status"), one_var("kelas_lab","Ward class"), one_var("own","Facility ownership"),
  one_var("island","Island group"), one_var("acsc_type","ACSC type"),
  one_var("disease_group","Disease group")))[, .(variable, level, epi_w, pct_epi, cost_b, pct_cost,
                                                 cost_per_epi, los_mean, cfr)]
D$t1_by_year <- e[, .(n_raw = .N, epi_w = sum(w), cost_b = sum(cost_w)/1e9,
                      cost_per_epi = sum(cost_w)/sum(w)/1e6, los_mean = weighted.mean(los, w),
                      cfr = 100*weighted.mean(died, w),
                      pct_chronic_cost = 100*sum(cost_w[acsc_type=="Chronic"])/sum(cost_w),
                      pct_female = 100*weighted.mean(sex_lab=="Perempuan", w),
                      age_mean = weighted.mean(age, w, na.rm = TRUE)), by = yr][order(yr)]
D$t1_by_year <- supp(D$t1_by_year)

## ---- D. Where the growth came from ----------------------------------------------------------
D$d_group_yr <- supp(e[, .(n_raw = .N, epi_w = sum(w), cost_b = sum(cost_w)/1e9,
                           cost_per_epi = sum(cost_w)/sum(w)/1e6),
                       by = .(disease_group, yr)])[order(disease_group, yr)]
## Shift-share on the whole cohort: total cost = episodes x cost per episode. Between the first
## and last year the change decomposes into a volume term, a unit-cost term, and their interaction.
yy <- e[, .(epi = sum(w), cost = sum(cost_w)), by = yr][order(yr)][, cpe := cost/epi]
y0 <- yy[1]; y1 <- yy[.N]
D$d_shiftshare <- data.table(
  component = c("Cost in the first year, Rp billion", "Cost in the last year, Rp billion",
                "Total change, Rp billion", "Attributable to episode volume, Rp billion",
                "Attributable to cost per episode, Rp billion", "Interaction, Rp billion"),
  value = c(y0$cost/1e9, y1$cost/1e9, (y1$cost-y0$cost)/1e9,
            (y1$epi-y0$epi)*y0$cpe/1e9, y0$epi*(y1$cpe-y0$cpe)/1e9,
            (y1$epi-y0$epi)*(y1$cpe-y0$cpe)/1e9))
D$d_shiftshare[, pct_of_change := 100*value/((y1$cost-y0$cost)/1e9)]
D$d_shiftshare[1:2, pct_of_change := NA_real_]
## The same decomposition within each disease group, so a group that grew on price is separable
## from one that grew on volume.
gg <- e[yr %in% c(y0$yr, y1$yr), .(epi = sum(w), cost = sum(cost_w), n_raw = .N),
        by = .(disease_group, yr)][, cpe := cost/epi]
gw <- dcast(gg, disease_group ~ yr, value.var = c("epi","cost","cpe","n_raw"))
setnames(gw, sub(paste0("_", y0$yr), "_0", names(gw))); setnames(gw, sub(paste0("_", y1$yr), "_1", names(gw)))
gw <- gw[complete.cases(gw)]
gw[, `:=`(n_raw = pmin(n_raw_0, n_raw_1),
          change_b = (cost_1-cost_0)/1e9,
          volume_b = (epi_1-epi_0)*cpe_0/1e9,
          price_b  = epi_0*(cpe_1-cpe_0)/1e9,
          inter_b  = (epi_1-epi_0)*(cpe_1-cpe_0)/1e9)]
D$d_group_decomp <- supp(gw[, .(disease_group, n_raw, change_b, volume_b, price_b, inter_b,
                                pct_from_price = 100*price_b/change_b)])[order(-change_b)]
## Rank stability of the leading conditions across years.
cy <- e[, .(cost = sum(cost_w), n_raw = .N), by = .(disease_name, yr)]
cy[, rank := frank(-cost), by = yr]
top15 <- cy[yr == y1$yr][order(rank)][1:15, disease_name]
D$d_rank_stability <- dcast(cy[disease_name %in% top15], disease_name ~ yr, value.var = "rank")
sp <- cy[, .(disease_name, yr, rank)]
yrs <- sort(unique(cy$yr))
D$d_rank_spearman <- rbindlist(lapply(yrs[-1], function(y) {
  a <- sp[yr == yrs[1]]; b <- sp[yr == y]
  m <- merge(a, b, by = "disease_name")
  data.table(year = y, n_conditions = nrow(m),
             spearman_vs_first_year = cor(m$rank.x, m$rank.y, method = "spearman")) }))

## ---- G. Decomposing the Gini -----------------------------------------------------------------
decomp <- function(var, label) {
  s <- e[, .(mu = sum(cost_w)/sum(w), w = sum(w), n_raw = .N), by = .(g = as.character(get(var)))]
  s <- s[n_raw >= MINCELL]
  between <- gini_w(s$mu, s$w)
  wi <- e[, .(g = as.character(get(var)), cost, w)][g %in% s$g][
    , .(gi = gini_w(cost, w), sh_w = sum(w), sh_c = sum(cost*w)), by = g]
  within <- sum(wi$gi * (wi$sh_w/sum(wi$sh_w)) * (wi$sh_c/sum(wi$sh_c)))
  data.table(stratifier = label, k = nrow(s), gini_total = gini_w(e$cost, e$w),
             between = between, within = within,
             residual = gini_w(e$cost, e$w) - between - within) }
D$g_decomp <- rbindlist(lapply(list(c("disease_group","Disease group"), c("acsc_type","ACSC type"),
                                    c("prov_nm","Province"), c("seg_lab","Membership segment"),
                                    c("kelas_lab","Ward class"), c("agegrp","Age group"),
                                    c("own","Facility ownership"), c("island","Island group")),
                               function(v) decomp(v[1], v[2])))
D$g_decomp[, pct_between := 100*between/gini_total]

## ---- S. Does the headline survive twelve other specifications --------------------------------
spec <- function(label, dt, wt) data.table(specification = label, n_raw = nrow(dt),
  gini = gini_w(dt$cost, wt), top10 = 100*topshare(dt$cost, wt, .10),
  top1 = 100*topshare(dt$cost, wt, .01))
## Concentration in every year, by the same functions
D$t_year_conc <- e[, .(gini = gini_w(cost, w), top10 = 100*topshare(cost, w, .10), top5 = 100*topshare(cost, w, .05), top1 = 100*topshare(cost, w, .01)), by = .(yr)][order(yr)]
p99 <- quantile(e$cost, .99); p999 <- quantile(e$cost, .999)
pt <- e[, .(cost = sum(cost_w)/mean(w), w = mean(w)), by = pid]   # person-level, weight preserved
ptt <- e[, .(cost = sum(cost), w = mean(w)), by = pid]
D$s_sensitivity <- rbindlist(list(
  spec("As published: weighted, per admission", e, e$w),
  spec("Unweighted, per admission", e, rep(1, nrow(e))),
  spec("Per person rather than per admission", ptt, ptt$w),
  spec("Cost top-coded at the 99th percentile", e[, .(cost = pmin(cost, p99))], e$w),
  spec("Cost top-coded at the 99.9th percentile", e[, .(cost = pmin(cost, p999))], e$w),
  spec("Excluding admissions that ended in death", e[died == 0], e[died == 0]$w),
  spec("Excluding stays longer than 30 days", e[los <= 30], e[los <= 30]$w),
  spec("Excluding the catastrophic tail above the 90th percentile", e[catastrophic == 0], e[catastrophic == 0]$w),
  spec("Chronic conditions only", e[acsc_type == "Chronic"], e[acsc_type == "Chronic"]$w),
  spec("Acute conditions only", e[acsc_type == "Acute"], e[acsc_type == "Acute"]$w),
  spec("Latest year only", e[yr == y1$yr], e[yr == y1$yr]$w),
  spec("First year only", e[yr == y0$yr], e[yr == y0$yr]$w),
  spec("Government facilities only", e[own == "Pemerintah"], e[own == "Pemerintah"]$w),
  spec("Private facilities only", e[own != "Pemerintah"], e[own != "Pemerintah"]$w)))
D$s_sensitivity[, `:=`(gini_delta = gini - gini[1], top10_delta = top10 - top10[1])]
D$s_sensitivity <- supp(D$s_sensitivity)

## ---- R. Provincial concentration -------------------------------------------------------------
pv <- e[, .(n_raw = .N, epi_w = sum(w), cost_b = sum(cost_w)/1e9,
            gini = gini_w(cost, w), top10 = 100*topshare(cost, w, .10),
            cost_per_epi = sum(cost_w)/sum(w)/1e6, cfr = 100*weighted.mean(died, w),
            pct_chronic = 100*sum(cost_w[acsc_type=="Chronic"])/sum(cost_w)), by = .(prov_nm, island)]
pop <- as.data.table(A$by_prov)[, .(prov_nm, wpop, rate100k)]
D$r_prov_conc <- supp(merge(pv, pop, by = "prov_nm", all.x = TRUE))[
  , cost_per_100k_juta := cost_b*1e9/wpop*1e5/1e6][order(-cost_b)]
D$r_prov_quadrant <- copy(D$r_prov_conc)[, .(prov_nm, island, rate100k, cost_per_epi, cost_b,
  quadrant = fifelse(rate100k >= median(rate100k, na.rm=TRUE) & cost_per_epi >= median(cost_per_epi, na.rm=TRUE), "High rate, high unit cost",
             fifelse(rate100k >= median(rate100k, na.rm=TRUE), "High rate, low unit cost",
             fifelse(cost_per_epi >= median(cost_per_epi, na.rm=TRUE), "Low rate, high unit cost", "Low rate, low unit cost"))))][order(-cost_b)]

## ---- B. The bed-day, not the admission -------------------------------------------------------
D$b_bedday <- supp(e[los > 0, .(n_raw = .N, beddays_w = sum(w*los), cost_b = sum(cost_w)/1e9,
                                cost_per_bedday_juta = sum(cost_w)/sum(w*los)/1e6,
                                los_mean = weighted.mean(los, w)),
                     by = .(disease_group)])[order(-cost_b)]
D$b_bedday_type <- supp(e[los > 0, .(n_raw = .N, beddays_w = sum(w*los), cost_b = sum(cost_w)/1e9,
                                     cost_per_bedday_juta = sum(cost_w)/sum(w*los)/1e6,
                                     los_mean = weighted.mean(los, w)),
                          by = .(acsc_type, kelas_lab)])[order(acsc_type, kelas_lab)]
e[, los_band := cut(los, c(-1,1,3,7,14,30,Inf),
                    labels = c("1 day","2 to 3","4 to 7","8 to 14","15 to 30","over 30"))]
D$b_los_cost <- supp(e[, .(n_raw = .N, epi_w = sum(w), pct_epi = 100*sum(w)/TOT_W,
                           cost_b = sum(cost_w)/1e9, pct_cost = 100*sum(cost_w)/TOT_C,
                           cost_per_epi = sum(cost_w)/sum(w)/1e6,
                           cost_per_bedday_juta = sum(cost_w)/sum(w*pmax(los,1))/1e6,
                           cfr = 100*weighted.mean(died, w)), by = los_band][order(los_band)])

## ---- A. How much of the geographic gap is age composition ------------------------------------
## Kitagawa: the difference in cost per admission between a group and the national figure splits
## into what the group's age mix contributes and what its within-age cost contributes.
kit <- function(var, label) {
  nat <- e[!is.na(agegrp), .(p = sum(w), c = sum(cost_w)/sum(w)), by = agegrp][, p := p/sum(p)]
  g <- e[!is.na(agegrp), .(n_raw = .N, p = sum(w), c = sum(cost_w)/sum(w)),
         by = .(grp = as.character(get(var)), agegrp)][, p := p/sum(p), by = grp]
  g[nat, on = "agegrp", `:=`(pn = i.p, cn = i.c)]
  g[, `:=`(comp = (p-pn)*(c+cn)/2, rate = (c-cn)*(p+pn)/2)]
  out <- g[!is.na(grp), .(n_raw = min(n_raw), composition_juta = sum(comp)/1e6,
                          rate_juta = sum(rate)/1e6), by = grp]
  out[, `:=`(stratifier = label, total_gap_juta = composition_juta + rate_juta)]
  out[, pct_from_composition := fifelse(abs(total_gap_juta) < 0.05, NA_real_,
                                        100*composition_juta/total_gap_juta)]
  supp(out)[order(-abs(total_gap_juta))] }
D$a_kitagawa_island <- kit("island", "Island group")
D$a_kitagawa_segment <- kit("seg_lab", "Membership segment")
D$a_kitagawa_type <- kit("acsc_type", "ACSC type")

## ---- I. Severity, read from the INA-CBG code label -------------------------------------------
e[, severity := fcase(grepl("BERAT$", inacbg), "Severe", grepl("SEDANG$", inacbg), "Moderate",
                      grepl("RINGAN$", inacbg), "Mild", default = "Not stated")]
D$i_severity <- supp(e[, .(n_raw = .N, epi_w = sum(w), pct_epi = 100*sum(w)/TOT_W,
                           cost_b = sum(cost_w)/1e9, pct_cost = 100*sum(cost_w)/TOT_C,
                           cost_per_epi = sum(cost_w)/sum(w)/1e6, los_mean = weighted.mean(los, w),
                           cfr = 100*weighted.mean(died, w)), by = severity])[order(-pct_cost)]
D$i_severity_type <- supp(e[, .(n_raw = .N, epi_w = sum(w), cost_b = sum(cost_w)/1e9,
                                cost_per_epi = sum(cost_w)/sum(w)/1e6,
                                cfr = 100*weighted.mean(died, w)),
                            by = .(acsc_type, severity)])[order(acsc_type, severity)]
D$i_severity_yr <- supp(e[, .(n_raw = .N, pct_cost = 100*sum(cost_w)/sum(e$cost_w[e$yr == .BY$yr]),
                              cost_per_epi = sum(cost_w)/sum(w)/1e6), by = .(yr, severity)])[order(yr, severity)]

## ---- disclosure assertion --------------------------------------------------------------------
ID <- c("pid","hh","dob","nik","nama","name")
for (n in names(D)) {
  x <- D[[n]]
  if (length(intersect(tolower(names(x)), ID))) stop("output ", n, " carries an identifying column")
  if (nrow(x) > 5000) stop("output ", n, " is row-level (", nrow(x), " rows)")
}
dir.create("depth", showWarnings = FALSE)
for (n in names(D)) fwrite(D[[n]], file.path("depth", paste0(n, ".csv")))
write_json(list(
  growth_pct_from_price = 100*(y0$epi*(y1$cpe-y0$cpe))/(y1$cost-y0$cost),
  growth_pct_from_volume = 100*((y1$epi-y0$epi)*y0$cpe)/(y1$cost-y0$cost),
  gini_between_group_pct = D$g_decomp[stratifier == "Disease group", pct_between],
  gini_between_prov_pct = D$g_decomp[stratifier == "Province", pct_between],
  sens_gini_min = min(D$s_sensitivity$gini, na.rm = TRUE),
  sens_gini_max = max(D$s_sensitivity$gini, na.rm = TRUE),
  spearman_last = D$d_rank_spearman[.N, spearman_vs_first_year],
  severe_cost_share = D$i_severity[severity == "Severe", pct_cost],
  cost_per_bedday_overall = sum(e$cost_w)/sum(e$w*pmax(e$los,1))/1e6),
  "depth/_depth2_numbers.json", auto_unbox = TRUE, pretty = TRUE)
cat("depth2 outputs:", length(D), "tables\n")
cat(sprintf("growth: %.0f%% price, %.0f%% volume\n",
            100*(y0$epi*(y1$cpe-y0$cpe))/(y1$cost-y0$cost),
            100*((y1$epi-y0$epi)*y0$cpe)/(y1$cost-y0$cost)))
cat(sprintf("Gini between disease groups: %.1f%% of total; across provinces: %.1f%%\n",
            D$g_decomp[stratifier=="Disease group", pct_between],
            D$g_decomp[stratifier=="Province", pct_between]))
cat(sprintf("Gini across 14 specifications: %.3f to %.3f\n",
            min(D$s_sensitivity$gini, na.rm=TRUE), max(D$s_sensitivity$gini, na.rm=TRUE)))
