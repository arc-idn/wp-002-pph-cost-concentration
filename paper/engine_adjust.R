## Age-sex standardisation of every comparison of an outcome across groups. Reads the rows of single admissions from the closed folder ARC_LOCAL and
## counts of members from the claims database; writes aggregate tables only (pph_cost_adjusted.rds). Method: see R/02c_adjust.R and the Methods.
suppressPackageStartupMessages({library(data.table); library(DBI); library(RPostgres); library(bit64)}); setDTthreads(2)
LOCAL <- path.expand(Sys.getenv("ARC_LOCAL", "data_local"))
con <- dbConnect(RPostgres::Postgres(), dbname = Sys.getenv("BPJS_PG_DB", "bpjs_data"), host = Sys.getenv("BPJS_PG_HOST", "/var/run/postgresql"),
                 user = Sys.getenv("BPJS_PG_USER", Sys.info()[["user"]]))
fix64 <- function(x) { if (is.data.frame(x)) { x[] <- lapply(x, function(c) if (inherits(c, "integer64")) as.numeric(c) else c); x }
  else if (is.list(x)) lapply(x, fix64) else if (inherits(x, "integer64")) as.numeric(x) else x }
band10 <- function(age) cut(age, c(-Inf, seq(10, 80, 10), Inf), right = FALSE,
                            labels = c("0-9", "10-19", "20-29", "30-39", "40-49", "50-59", "60-69", "70-79", "80+"))
ok_age <- function(a) !is.na(a) & a >= 0 & a <= 110
make_adjusted <- function() {
  e <- as.data.table(fix64(readRDS(file.path(LOCAL, "epi_main.rds"))))
  e[, severity := fcase(grepl("BERAT$", inacbg), "Severe", grepl("SEDANG$", inacbg), "Moderate",
                        grepl("RINGAN$", inacbg), "Mild", default = "Not stated")]
  e[, ok := sex %in% 1:2 & ok_age(age) & !is.na(w)]
  e[(ok), `:=`(k = paste(sex, band10(age)), ka = as.character(band10(age)))]

  # ---- the patient standard: one row per patient, at the latest year of admission, the largest weight of that year -------
  pt <- e[(ok)][order(pid, -yr, -w)][, .SD[1], by = pid]
  SK <- pt[, .(s = sum(w)), by = k][, s := s / sum(s)]; SK <- setNames(SK$s, SK$k)
  SA <- pt[, .(s = sum(w)), by = ka][, s := s / sum(s)]; SA <- setNames(SA$s, SA$ka)   # age only, for the comparison by sex
  lack <- c()

  # ---- admission outcomes by group: crude from every admission (the paper's value), standardised from those with an age --
  ds <- function(by, d = e, kcol = "k", std = SK) {
    cr <- d[, .(n = .N, wt = sum(w), cost_crude = sum(cost * w) / sum(w) / 1e6, los_crude = sum(los * w) / sum(w),
                cfr_crude = 100 * sum(died * w) / sum(w)), by = by]
    st <- d[(ok), .(cost = sum(cost * w) / sum(w) / 1e6, los = sum(los * w) / sum(w), died = sum(died * w) / sum(w)),
            by = c(by, kcol)]
    st[, s := std[get(kcol)]]
    ad <- st[, .(cost_adj = sum(s * cost) / sum(s), los_adj = sum(s * los) / sum(s), cfr_adj = 100 * sum(s * died) / sum(s),
                 lack = 1 - sum(s)), by = by]
    out <- merge(cr, ad, by = by, all.x = TRUE)
    lack <<- c(lack, setNames(out$lack, apply(out[, ..by], 1, paste, collapse = " / ")))
    out[]
  }
  type <- ds("acsc_type")
  sev <- ds("severity")
  sev_type <- ds(c("acsc_type", "severity"))
  island <- ds("island")[!is.na(island)]
  prov <- ds(c("prov", "prov_nm")); prov[is.na(prov_nm), prov_nm := "Not recorded"]
  # the admissions without a recorded province are not a province: no standardised value (n/a), as for an unrecorded segment
  prov[prov_nm == "Not recorded", `:=`(cost_adj = NA_real_, los_adj = NA_real_, cfr_adj = NA_real_, lack = NA_real_)]
  lack <- lack[names(lack) != "NA / NA"]
  seg <- ds("seg_lab"); pbi <- ds("pbi")[!is.na(pbi)]; kelas <- ds("kelas_lab"); own <- ds("own")
  group <- ds("disease_group")
  sex <- ds("sex_lab", kcol = "ka", std = SA)

  # ---- cost per bed-day by condition type and ward class (stays of one day or more, as the paper's table) ----------------
  b <- e[los > 0]
  bcr <- b[, .(n = .N, bedday_crude = sum(cost * w) / sum(los * w) / 1e6, los_crude = sum(los * w) / sum(w)),
           by = .(acsc_type, kelas_lab)]
  bst <- b[(ok), .(cost = sum(cost * w) / sum(w) / 1e6, los = sum(los * w) / sum(w)), by = .(acsc_type, kelas_lab, k)]
  bst[, s := SK[k]]
  bad <- bst[, .(bedday_adj = sum(s * cost) / sum(s * los), los_adj = sum(s * los) / sum(s), lack = 1 - sum(s)),
             by = .(acsc_type, kelas_lab)]
  bedday <- merge(bcr, bad, by = c("acsc_type", "kelas_lab"), all.x = TRUE)
  lack <- c(lack, setNames(bedday$lack, paste(bedday$acsc_type, bedday$kelas_lab, sep = " / ")))

  # ---- admissions per 100,000 members by province, standardised to all 2024 members (age in 2024 on both sides) ---------
  m <- as.data.table(dbGetQuery(con, "SELECT left(trim(\"PSTV10\"::text),2) AS prov, \"PSTV05\"::int AS sex, (2024 - extract(year from \"PSTV03\"::date))::int AS age,
    count(*)::int AS n, sum(COALESCE(\"PSTV15\",1))::float8 AS w FROM reguler.member WHERE member_year='2024' GROUP BY 1,2,3"))
  m[, ok := sex %in% 1:2 & ok_age(age)]; m[(ok), k := paste(sex, band10(age))]
  e[, age24 := 2024L - as.integer(format(dob, "%Y"))]
  e[, ok24 := sex %in% 1:2 & ok_age(age24) & !is.na(w)]; e[(ok24), k24 := paste(sex, band10(age24))]
  MK <- m[(ok), .(s = sum(w)), by = k][, s := s / sum(s)]; MK <- setNames(MK$s, MK$k)
  provs <- intersect(prov$prov[prov$prov_nm != "Not recorded"], unique(m$prov))
  rate_prov <- rbindlist(lapply(provs, function(g) {
    mg <- m[prov == g]; eg <- e[!is.na(prov) & prov == g]
    Mk <- mg[(ok), .(M = sum(w)), by = k]
    Ak <- eg[(ok24), .(A = sum(w), A2 = sum(w^2)), by = .(k = k24)]
    x <- merge(Mk, Ak, by = "k", all.x = TRUE); x[is.na(A), `:=`(A = 0, A2 = 0)]
    x[, s := MK[k]]; sl <- sum(x$s); x[, s := s / sl]
    d <- 1e5 * sum(x$s * x$A / x$M); se <- 1e5 * sqrt(sum(x$s^2 * x$A2 / x$M^2))
    data.table(prov = g, admissions_wt = sum(eg$w), members_wt = sum(mg$w), rate_crude = 1e5 * sum(eg$w) / sum(mg$w),
               rate_adj = d, lo = max(0, d - 1.96 * se), hi = d + 1.96 * se, lack = 1 - sl)
  }))
  rate_prov <- merge(rate_prov, prov[, .(prov, prov_nm)], by = "prov")
  lack <- c(lack, setNames(rate_prov$lack, paste("members", rate_prov$prov_nm)))

  meta <- list(n_strata = length(SK), n_patients = nrow(pt), n_admissions = nrow(e), n_left_out = sum(!e$ok),
               pct_left_out = 100 * sum(e$w[!e$ok]) / sum(e$w), n_members_2024 = sum(m$n),
               n_standard_patients_wt = sum(pt$w), lack = lack,
               lack_max_outcomes = max(lack[!grepl("^members ", names(lack))], na.rm = TRUE),
               lack_max_rates = max(rate_prov$lack))
  out <- list(type = type, sev = sev, sev_type = sev_type, bedday = bedday, island = island, prov = prov, seg = seg,
              pbi = pbi, kelas = kelas, own = own, group = group, sex = sex, rate_prov = rate_prov, meta = meta)
  out
}
ADJ <- make_adjusted(); dbDisconnect(con)
stopifnot(!any(c("pid", "hh", "dob") %in% unlist(lapply(ADJ[names(ADJ) != "meta"], names))))
saveRDS(ADJ, "pph_cost_adjusted.rds"); cat("adjusted tables:", length(ADJ) - 1, "\n")
