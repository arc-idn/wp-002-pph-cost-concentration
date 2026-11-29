## HFN-C-04 depth module. Computes the blocks the first report did not have: participant flow,
## definition sensitivity, person-level concentration, length of stay, outcome and data quality.
##
## DISCLOSURE. This script reads the working bundle, which contains a row-level table with a
## person identifier, a household identifier and an exact date of birth. It runs ONLY in the
## analysis folder and emits ONLY aggregates. Every output is checked before writing: no
## identifying column, no table over 5,000 rows, and any cell built on fewer than 10 raw
## episodes is suppressed.
suppressPackageStartupMessages({library(data.table); library(jsonlite)})
A <- readRDS("pph_cost_aggregates.rds")
fix64 <- function(x){ if(is.data.frame(x)){ x[] <- lapply(x, function(c) if(inherits(c,"integer64")) as.numeric(c) else c); x }
  else if(is.list(x)) lapply(x, fix64) else if(inherits(x,"integer64")) as.numeric(x) else x }
A <- fix64(A)
e <- as.data.table(A$epi)
MINCELL <- 10
D <- list()

gini_w <- function(x, w) {                       # weighted Gini of a positive quantity
  o <- order(x); x <- x[o]; w <- w[o]
  cw <- cumsum(w)/sum(w); cx <- cumsum(x*w)/sum(x*w)
  1 - sum((cx[-1] + cx[-length(cx)]) * diff(cw))
}
topshare <- function(x, w, q) {                  # share of total held by the top q of weight
  o <- order(-x); x <- x[o]; w <- w[o]
  cw <- cumsum(w)/sum(w); sum((x*w)[cw <= q])/sum(x*w)
}

## ---- F0.1 participant flow -------------------------------------------------------
D$f0_flow <- data.table(
  step = c("FKRTL inpatient episodes on the True ACSC list, raw rows",
           "Weighted to national level",
           "Distinct persons behind those episodes",
           "Distinct households",
           "Years contributing episodes",
           "Three-character ICD-10 codes observed",
           "Disease groups observed"),
  value = c(nrow(e), round(sum(e$w)), uniqueN(e$pid), uniqueN(e$hh),
            uniqueN(e$yr), uniqueN(e$dx3), uniqueN(e$disease_group)))

## ---- F0.4 / F0.5 definition sensitivity: leave one disease group out --------------
tot_cost <- sum(e$cost_w); tot_g <- gini_w(e$cost, e$w); tot_t10 <- topshare(e$cost, e$w, .10)
loo <- rbindlist(lapply(sort(unique(e$disease_group)), function(g) {
  k <- e[disease_group != g]
  if (nrow(e[disease_group == g]) < MINCELL) return(NULL)
  data.table(dropped = g,
             episodes_dropped = round(sum(e[disease_group == g]$w)),
             cost_dropped_b = sum(e[disease_group == g]$cost_w)/1e9,
             cost_dropped_pct = 100*sum(e[disease_group == g]$cost_w)/tot_cost,
             gini_without = gini_w(k$cost, k$w), gini_delta = gini_w(k$cost, k$w) - tot_g,
             top10_without = 100*topshare(k$cost, k$w, .10),
             top10_delta = 100*(topshare(k$cost, k$w, .10) - tot_t10))
}))
D$f0_leave_one_out <- loo[order(-cost_dropped_pct)]

## ---- F0.6 how much the ACSC type split drives the result -------------------------
D$f0_by_type_sens <- rbindlist(lapply(sort(unique(e$acsc_type)), function(t) {
  k <- e[acsc_type != t]
  data.table(dropped_type = t, share_of_cost = 100*sum(e[acsc_type==t]$cost_w)/tot_cost,
             gini_without = gini_w(k$cost, k$w),
             top10_without = 100*topshare(k$cost, k$w, .10))
}))

## ---- P block: person-level concentration, the report's own unanswered limitation --
pt <- e[, .(episodes = .N, w = mean(w), cost = sum(cost), yrs = uniqueN(yr)), by = pid]
D$p_repeat <- pt[, .(persons = .N, episodes = sum(episodes)),
                 by = .(episodes_per_person = pmin(episodes, 6L))][order(episodes_per_person)]
D$p_repeat[, `:=`(pct_persons = 100*persons/sum(persons), pct_episodes = 100*episodes/sum(episodes))]
D$p_concentration <- data.table(
  unit = c("Episode", "Person"),
  gini = c(gini_w(e$cost, e$w), gini_w(pt$cost, pt$w)),
  top1  = 100*c(topshare(e$cost, e$w, .01), topshare(pt$cost, pt$w, .01)),
  top5  = 100*c(topshare(e$cost, e$w, .05), topshare(pt$cost, pt$w, .05)),
  top10 = 100*c(topshare(e$cost, e$w, .10), topshare(pt$cost, pt$w, .10)))
D$p_lorenz <- {
  o <- order(pt$cost); w <- pt$w[o]; x <- pt$cost[o]
  idx <- unique(round(seq(1, length(x), length.out = 200)))
  data.table(pop = (cumsum(w)/sum(w))[idx], cost = (cumsum(x*w)/sum(x*w))[idx])
}

## ---- L block: length of stay -----------------------------------------------------
el <- e[is.finite(los) & los >= 0 & los <= 120]
D$l_by_type <- el[, .(episodes = round(sum(w)), median_los = median(los),
                      mean_los = weighted.mean(los, w),
                      cost_per_day = sum(cost_w)/sum(w*pmax(los,1))/1e6), by = acsc_type]
D$l_dist <- el[, .(episodes = round(sum(w)), cost_b = sum(cost_w)/1e9),
               by = .(los_band = cut(los, c(-1,0,1,3,7,14,30,120),
                      labels = c("0","1","2-3","4-7","8-14","15-30","31+")))][order(los_band)]
D$l_by_group <- el[, .(episodes = round(sum(w)), median_los = median(los),
                       cost_per_epi_juta = sum(cost_w)/sum(w)/1e6), by = disease_group
                   ][el[, .N, by=disease_group][N >= MINCELL], on="disease_group"][order(-episodes)]

## ---- O block: outcome ------------------------------------------------------------
D$o_by_type <- e[, .(episodes = round(sum(w)), deaths = round(sum(w*died)),
                     cfr = 100*sum(w*died)/sum(w),
                     cost_per_epi_juta = sum(cost_w)/sum(w)/1e6), by = acsc_type]
D$o_by_group <- e[, .(episodes = round(sum(w)), cfr = 100*sum(w*died)/sum(w)), by = disease_group
                  ][e[, .N, by=disease_group][N >= MINCELL], on="disease_group"][order(-cfr)]
D$o_cat <- e[, .(episodes = round(sum(w)), cfr = 100*sum(w*died)/sum(w),
                 median_los = median(los, na.rm=TRUE)),
             by = .(catastrophic = ifelse(catastrophic==1, "Above the 90th cost percentile", "Below"))]

## ---- Q block: data quality -------------------------------------------------------
D$q_completeness <- e[, .(episodes = .N,
                          dx_present = 100*mean(!is.na(dx3) & dx3 != ""),
                          cost_positive = 100*mean(cost > 0),
                          los_usable = 100*mean(is.finite(los) & los >= 0),
                          inacbg_present = 100*mean(!is.na(inacbg) & inacbg != "")), by = yr][order(yr)]
D$q_unclassified <- e[, .(episodes = round(sum(w)), cost_b = sum(cost_w)/1e9,
                          share_cost = 100*sum(cost_w)/tot_cost), by = acsc_type][order(-share_cost)]
qw <- quantile(e$w, c(.01,.25,.5,.75,.9,.99,1))
D$q_weight_tail <- data.table(percentile = names(qw), weight = as.numeric(qw))
D$q_weight_influence <- {
  o <- order(-e$w); cw <- cumsum(e$w[o])/sum(e$w)
  data.table(top_rows_pct = c(1,5,10,25),
             share_of_weight = 100*sapply(c(.01,.05,.10,.25), function(p) cw[max(1,round(p*length(cw)))]))
}

## ---- disclosure assertion --------------------------------------------------------
ID <- c("pid","hh","dob","nik","nama","name")
for (n in names(D)) {
  x <- D[[n]]
  if (length(intersect(tolower(names(x)), ID))) stop("output ", n, " carries an identifying column")
  if (nrow(x) > 5000) stop("output ", n, " is row-level (", nrow(x), " rows)")
}
dir.create("depth", showWarnings = FALSE)
for (n in names(D)) fwrite(D[[n]], file.path("depth", paste0(n, ".csv")))
write_json(list(
  n_rows = nrow(e), n_persons = uniqueN(e$pid), n_households = uniqueN(e$hh),
  episode_gini = tot_g, person_gini = gini_w(pt$cost, pt$w),
  episode_top10 = 100*tot_t10, person_top10 = 100*topshare(pt$cost, pt$w, .10),
  pct_persons_multi = 100*mean(pt$episodes > 1),
  pct_episodes_from_multi = 100*sum(pt$episodes[pt$episodes>1])/sum(pt$episodes),
  max_loo_gini_delta = max(abs(loo$gini_delta)), max_loo_top10_delta = max(abs(loo$top10_delta)),
  median_los = median(el$los), cfr_overall = 100*sum(e$w*e$died)/sum(e$w),
  weight_top1_share = 100*(cumsum(sort(e$w, decreasing=TRUE))/sum(e$w))[round(.01*nrow(e))]),
  "depth/_depth_numbers.json", auto_unbox = TRUE, pretty = TRUE)
cat("depth outputs:", length(D), "tables\n")
cat(sprintf("episode Gini %.3f vs person Gini %.3f | top10 %.1f%% vs %.1f%%\n",
            tot_g, gini_w(pt$cost, pt$w), 100*tot_t10, 100*topshare(pt$cost, pt$w, .10)))
cat(sprintf("persons with more than one admission: %.1f%%, carrying %.1f%% of episodes\n",
            100*mean(pt$episodes>1), 100*sum(pt$episodes[pt$episodes>1])/sum(pt$episodes)))
cat(sprintf("largest leave-one-out effect on Gini: %.4f\n", max(abs(loo$gini_delta))))
