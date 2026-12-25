## Step 4b: age-sex standardisation of every comparison of an outcome across groups.
## Reads:  pph_cost_adjusted.rds, the aggregate tables of engine_adjust.R, each with the crude value beside the standardised one.
## Method: strata are 10-year age bands (0-9 to 70-79, then 80 or more) by sex, 18 strata. Admission outcomes use the age at
##         admission (the paper's age) and are directly standardised to the weighted age-sex structure of all patients with a
##         preventable admission, one row per patient at the latest year of admission with the largest weight of that year.
##         Within a stratum a mean or a share is weighted with PSTV15, as in the paper. Cost per bed-day is the standardised cost
##         per admission over the standardised stay. Provincial rates use the age in 2024 (2024 minus the year of birth) on both
##         sides, admissions and members, and are directly standardised to the weighted age-sex structure of all 2024 members,
##         with 95% intervals. A stratum with no admission (or no member) in a group is left out and the standard renormalised
##         over the strata present (meta records how much). Admissions without a recorded age are left out of the standardised
##         values only. Counts and shares that describe who is served or where spending lands stay crude.
ADJ <- readRDS("pph_cost_adjusted.rds")
ADJ[names(ADJ) != "meta"] <- lapply(ADJ[names(ADJ) != "meta"], relab)

## ---- where each value goes: the standardised value replaces the crude one in the objects the text, the five figures and the
## ---- supplementary exhibits read; the crude value stays beside it in a column ending _crude (printed in the supplementary
## ---- tables). A group whose admissions leave more than a quarter of the standard empty gets no standardised value (NA,
## ---- printed as n/a): the rescaled standard would no longer be the common one (conditions of type Other occur mostly in
## ---- infants). Every crude column is checked against the paper's own value before the swap.
ADJ_MIN_COVER <- 0.75
ADJ_NA <- "n/a"
for (nm in setdiff(names(ADJ), c("meta", "rate_prov"))) {
  d <- ADJ[[nm]]; low <- which(!is.na(d$lack) & d$lack > 1 - ADJ_MIN_COVER)
  for (j in intersect(c("cost_adj", "los_adj", "cfr_adj", "bedday_adj"), names(d))) set(d, low, j, NA_real_)
  ADJ[[nm]] <- d
}
ADJ$meta$lack_max_printed <- max(ADJ$meta$lack[ADJ$meta$lack <= 1 - ADJ_MIN_COVER], na.rm = TRUE)
ADJ$meta$na_groups <- sort(names(ADJ$meta$lack)[!is.na(ADJ$meta$lack) & ADJ$meta$lack > 1 - ADJ_MIN_COVER])
adj_swap <- function(dt, adj, by, map, check = TRUE, keep_unmatched = FALSE) {
  dt <- as.data.table(copy(dt)); key_dt <- do.call(paste, c(lapply(by, function(b) dt[[b]]), sep = "\r"))
  key_adj <- do.call(paste, c(lapply(by, function(b) adj[[b]]), sep = "\r")); i <- match(key_dt, key_adj)
  for (col in names(map)) {
    src <- map[[col]]; crude_src <- sub("_adj$", "_crude", src)
    if (check) {                                                        # the crude value of the standardisation is the paper's
      ok <- !is.na(dt[[col]]) & !is.na(i)
      stopifnot(isTRUE(all.equal(dt[[col]][ok], adj[[crude_src]][i[ok]], tolerance = 1e-9)))
    }
    set(dt, NULL, paste0(col, "_crude"), dt[[col]])
    set(dt, NULL, col, fifelse(is.na(dt[[col]]), NA_real_, fifelse(is.na(i) & keep_unmatched, dt[[col]], adj[[src]][i])))
  }
  dt[]
}
A$by_type <- adj_swap(A$by_type, ADJ$type, "acsc_type", c(cost_per_epi_juta = "cost_adj", cfr = "cfr_adj"))
sev <- adj_swap(sev, ADJ$sev, "severity", c(cost_per_epi = "cost_adj", los_mean = "los_adj", cfr = "cfr_adj"))
sevt <- adj_swap(dp("i_severity_type"), ADJ$sev_type, c("acsc_type", "severity"), c(cost_per_epi = "cost_adj", cfr = "cfr_adj"))
bdts <- adj_swap(dp("b_bedday_type"), ADJ$bedday, c("acsc_type", "kelas_lab"),
                 c(cost_per_bedday_juta = "bedday_adj", los_mean = "los_adj"))
A$by_island <- adj_swap(A$by_island, ADJ$island, "island", c(cost_per_epi_juta = "cost_adj"))
A$by_prov <- adj_swap(A$by_prov, ADJ$prov, "prov", c(cost_per_epi_juta = "cost_adj", cfr = "cfr_adj"))
A$by_prov <- adj_swap(A$by_prov, ADJ$rate_prov, "prov", c(rate100k = "rate_adj"))
A$by_prov[, `:=`(rate_lo = ADJ$rate_prov$lo[match(prov, ADJ$rate_prov$prov)], rate_hi = ADJ$rate_prov$hi[match(prov, ADJ$rate_prov$prov)])]
rpc <- adj_swap(rpc, ADJ$prov, "prov_nm", c(cost_per_epi = "cost_adj", cfr = "cfr_adj"))
rpc <- adj_swap(rpc, merge(ADJ$rate_prov[, .(prov, rate_adj, rate_crude)], ADJ$prov[, .(prov, prov_nm)], by = "prov"), "prov_nm",
                c(rate100k = "rate_adj"))
# the four groups of provinces by the national medians of rate and unit cost, as the depth engine draws them
quad_of <- function(r, c) fifelse(is.na(r), "Not recorded", fifelse(r >= median(r, na.rm = TRUE) & c >= median(c, na.rm = TRUE), "High rate, high unit cost",
                         fifelse(r >= median(r, na.rm = TRUE), "High rate, low unit cost",
                         fifelse(c >= median(c, na.rm = TRUE), "Low rate, high unit cost", "Low rate, low unit cost"))))
rpq_crude <- dp("r_prov_quadrant")
stopifnot(identical(quad_of(rpc$rate100k_crude, rpc$cost_per_epi_crude), rpq_crude$quadrant[match(rpc$prov_nm, rpq_crude$prov_nm)]))
rpq <- rpc[, .(prov_nm, island, rate100k, cost_per_epi, cost_b, quadrant = quad_of(rate100k, cost_per_epi),
               quadrant_crude = quad_of(rate100k_crude, cost_per_epi_crude))][order(-cost_b)]
A$by_seg <- adj_swap(A$by_seg, ADJ$seg, "seg_lab", c(cost_per_epi_juta = "cost_adj"))
A$by_pbi <- adj_swap(A$by_pbi, ADJ$pbi, "pbi", c(cost_per_epi_juta = "cost_adj"))
A$by_kelas <- adj_swap(A$by_kelas, ADJ$kelas, "kelas_lab", c(cost_per_epi_juta = "cost_adj"))
A$by_own <- adj_swap(A$by_own, ADJ$own, "own", c(cost_per_epi_juta = "cost_adj"))
A$by_sex <- adj_swap(A$by_sex, ADJ$sex, "sex_lab", c(cost_per_epi_juta = "cost_adj"))
# Table 1 reads the characteristics table: the standardised cost per admission, stay and case fatality of every classification
# except age group (age is a stratum; crude) and sex (standardised for age only); the full table in the appendix stays crude.
T1_ADJ <- list(`Sex` = ADJ$sex[, .(level = sex_lab, cost_adj, los_adj, cfr_adj, cost_crude, los_crude, cfr_crude)],
               `Membership segment` = ADJ$seg[, .(level = seg_lab, cost_adj, los_adj, cfr_adj, cost_crude, los_crude, cfr_crude)],
               `Subsidy status` = ADJ$pbi[, .(level = pbi, cost_adj, los_adj, cfr_adj, cost_crude, los_crude, cfr_crude)],
               `Ward class` = ADJ$kelas[, .(level = kelas_lab, cost_adj, los_adj, cfr_adj, cost_crude, los_crude, cfr_crude)],
               `Facility ownership` = ADJ$own[, .(level = own, cost_adj, los_adj, cfr_adj, cost_crude, los_crude, cfr_crude)],
               `Island group` = ADJ$island[, .(level = island, cost_adj, los_adj, cfr_adj, cost_crude, los_crude, cfr_crude)],
               `Condition type` = ADJ$type[, .(level = acsc_type, cost_adj, los_adj, cfr_adj, cost_crude, los_crude, cfr_crude)])
T1_ADJ <- rbindlist(T1_ADJ, idcol = "variable")
t1s <- adj_swap(dp("t1_characteristics"), T1_ADJ, c("variable", "level"),
                c(cost_per_epi = "cost_adj", los_mean = "los_adj", cfr = "cfr_adj"), keep_unmatched = TRUE)
stopifnot(t1s[variable %in% c("Age group", "Disease group"), identical(cost_per_epi, cost_per_epi_crude) && identical(cfr, cfr_crude)],
          t1s[!variable %in% c("Age group", "Disease group"), all(!is.na(cost_per_epi) | level %in% c("Other", "Not recorded"))])
# Table cells: the standardised value, or n/a where the group has none; the crude value in its own column.
# (a cell without a crude value stays blank)
adjf <- function(x, d = 1, crude = numeric(length(x))) fifelse(is.na(crude), NA_character_, fifelse(is.na(x), ADJ_NA, rb(x, d)))
adjp <- function(x, d = 1, crude = numeric(length(x))) fifelse(is.na(crude), NA_character_, fifelse(is.na(x), ADJ_NA, pct(x, d)))
ADJ_NOTE <- "Standardised for age and sex to all patients with a preventable admission; n/a: too few age-sex strata."
