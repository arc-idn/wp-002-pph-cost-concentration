## Cost concentration of potentially preventable hospitalisation in JKN, 2017 to 2024
##
## COHORT = inpatient claims (FKL10=2) of the regular 1% household sample whose MAIN diagnosis (FKL17A, three characters) is one of
## the 281 core codes of INA-PPH, version 2 (ina_pph_v2_codes.csv; the program stops if the file differs from its sha256).
## ARC_VARIANT=main (default) counts by main diagnosis, as in the ARC flagship report on preventable hospitalisation;
## ARC_VARIANT=admdx counts the same codes by admission diagnosis (FKL15A). The second run feeds one comparison table.
## YEAR = year of admission (FKL03); a claim that two files of the sample carry counts once (FKL02). COST = FKL48, the verified amount.
## PROVINCE = first two digits of the district of residence (PSTV10); codes 98 and 99 are not provinces.
## ROWS OF SINGLE ADMISSIONS stay in the closed folder ARC_LOCAL and never enter this analysis folder; only aggregate tables are written here.
## RUN (needs the database): Rscript engine_pph_cost.R ; ARC_VARIANT=admdx Rscript engine_pph_cost.R ; then engine_depth.R and engine_depth2.R
suppressPackageStartupMessages({
  library(DBI); library(RPostgres); library(bit64)
  library(data.table); library(dplyr); library(tidyr)
})
OUT <- "."                                                     # run from this analysis folder
VARIANT <- Sys.getenv("ARC_VARIANT", "main"); stopifnot(VARIANT %in% c("main", "admdx"))
DX <- c(main = '"FKL17A"', admdx = '"FKL15A"')[[VARIANT]]
LOCAL <- path.expand(Sys.getenv("ARC_LOCAL", "data_local")); stopifnot(dir.exists(LOCAL))
LOG <- file.path(OUT, paste0("engine_", VARIANT, ".log"))
lg <- function(...) cat(sprintf("[%s] ", format(Sys.time(),"%H:%M:%S")), ..., "\n", file=LOG, append=TRUE)
cat("", file=LOG)
con <- dbConnect(RPostgres::Postgres(),
  dbname=Sys.getenv("BPJS_PG_DB","bpjs_data"), host=Sys.getenv("BPJS_PG_HOST","/var/run/postgresql"),
  port=as.integer(Sys.getenv("BPJS_PG_PORT","5432")), user=Sys.getenv("BPJS_PG_USER",Sys.info()[["user"]]))   # a password, if one is needed, comes from ~/.pgpass
q  <- function(sql) dbGetQuery(con, sql); ex <- function(sql) dbExecute(con, sql)
lg("connected")

## ---- ACSC master list -------------------------------------------------------
LIST_FILE <- file.path(OUT, "ina_pph_v2_codes.csv"); LIST_SHA <- "da16ec2bd8bdfa82dd42590e959980d1010152d36d790ff8be3f554c3e505fb6"
stopifnot(identical(digest::digest(file = LIST_FILE, algo = "sha256"), LIST_SHA))
acsc <- fread(LIST_FILE)[tier == "core", .(icd3 = toupper(trimws(icd3)), title, disease_name = condition, disease_group = group, acsc_type = type)]
true_codes <- sort(unique(acsc$icd3)); stopifnot(length(true_codes) == 281, !anyDuplicated(acsc$icd3))
acsc_map <- acsc[, .(icd3, disease_name, disease_group, acsc_type)]
lg("variant:", VARIANT, "| core codes of INA-PPH version 2:", length(true_codes))
codes_sql <- paste0("('", paste(true_codes, collapse="','"), "')")

## ---- icd3 helper for SQL ----------------------------------------------------
icd3 <- function(col) sprintf("upper(left(trim(%s),3))", col)

## ---- Build TEMP table: PPH inpatient episode universe -----------------------
## Episode = one FKRTL inpatient row with a diagnosis on the list (main diagnosis, or admission diagnosis for ARC_VARIANT=admdx).
## FKL10=2 = rawat inap (inpatient). FKL15A = admission (clinical) dx.
## every inpatient claim once, with its year of admission; the share of all inpatient spending uses the same rows
ex("DROP TABLE IF EXISTS inp")
ex("CREATE TEMP TABLE inp AS
SELECT DISTINCT ON (\"FKL02\") * FROM (
  SELECT *, extract(year from \"FKL03\"::date)::int AS adm_yr FROM reguler.fkrtl
  WHERE \"FKL10\"='2' AND year BETWEEN 2015 AND 2024 AND \"FKL03\" IS NOT NULL) x
ORDER BY \"FKL02\", year")
ex("DROP TABLE IF EXISTS pph_epi")
ex(sprintf("
CREATE TEMP TABLE pph_epi AS
SELECT (\"PSTV01\"::bigint)::text AS pid, \"PSTV02\" AS hh, adm_yr AS yr, %s AS dx3, \"PSTV05\" AS sex, \"PSTV08\" AS seg, \"PSTV03\" AS dob,
  left(trim(\"PSTV10\"::text),2) AS prov, \"PSTV07\" AS kelas, \"FKL07\" AS ownership, \"FKL14\" AS discharge,
  (\"FKL04\"::date - \"FKL03\"::date) AS los, COALESCE(\"PSTV15\",1)::numeric AS w, COALESCE(\"FKL48\",0)::numeric AS cost, \"FKL19A\" AS inacbg
FROM inp WHERE %s IN %s AND adm_yr BETWEEN 2017 AND 2024", icd3(DX), icd3(DX), codes_sql))   # from 2017: the sample is less complete in 2015 and 2016
ex("CREATE INDEX ON pph_epi (yr)")
ex("CREATE INDEX ON pph_epi (dx3)")
n_epi <- as.numeric(q("SELECT count(*) n FROM pph_epi")$n)
lg("PPH inpatient episodes (raw rows):", n_epi)

## Also build a TEMP for the FULL inpatient universe (all-cause ranap) to size
## the PPH share of total inpatient spend.
ex("DROP TABLE IF EXISTS allri")
ex("
CREATE TEMP TABLE allri AS
SELECT adm_yr AS yr, COALESCE(\"PSTV15\",1)::numeric AS w, COALESCE(\"FKL48\",0)::numeric AS cost
FROM inp WHERE adm_yr BETWEEN 2017 AND 2024")
lg("all-cause inpatient temp built")

## ==========================================================================
## Pull episode-level frame into R (manageable: PPH inpatient rows only)
## ==========================================================================
epi <- as.data.table(q("SELECT * FROM pph_epi"))
lg("episode frame rows:", nrow(epi))
# join disease metadata
epi <- merge(epi, acsc_map, by.x="dx3", by.y="icd3", all.x=TRUE)
epi[is.na(disease_name), disease_name := dx3]
epi[is.na(disease_group), disease_group := "Lainnya"]
epi[is.na(acsc_type), acsc_type := "Other"]
# weighted cost in IDR (national projection); cost_w in rupiah
epi[, cost_w := cost * w]
epi[, wcase  := w]               # weighted episode count
# age
epi[, dob := as.Date(dob)]
epi[, age := as.integer(floor(as.numeric(as.Date(paste0(yr,"-07-01")) - dob)/365.25))]
epi[age < 0 | age > 110, age := NA]
agb <- c(-1,0,4,9,14,19,29,44,59,69,Inf)
agl <- c("<1","1-4","5-14","15-19","20-29","30-44","45-59","60-69","70+")
# fix: 11 breaks => 10 labels; recompute properly
agb <- c(-1,0,4,14,29,44,59,69,Inf)
agl <- c("<1","1-4","5-14","15-29","30-44","45-59","60-69","70+")
epi[!is.na(age), agegrp := cut(age, breaks=agb, labels=agl)]
# sex label
epi[, sex_lab := fifelse(sex=="1","Laki-laki", fifelse(sex=="2","Perempuan", NA_character_))]
# segment label + PBI
seg_lab <- c("1"="Bukan Pekerja","2"="PBI APBN","3"="PBI APBD","4"="PBPU (mandiri)","5"="PPU","9"="Missing")
epi[, seg_lab := seg_lab[as.character(seg)]]
epi[is.na(seg_lab), seg_lab := "Missing"]
epi[, pbi := fifelse(seg %in% c("2","3"),"PBI", fifelse(seg %in% c("1","4","5"),"Non-PBI", NA_character_))]
# kelas label
kelas_lab <- c("1"="Kelas I","2"="Kelas II","3"="Kelas III","9"="Missing")
epi[, kelas_lab := kelas_lab[as.character(kelas)]]
epi[is.na(kelas_lab), kelas_lab := "Missing"]
# death flag
epi[, died := as.integer(discharge=="3")]
epi[is.na(died), died := 0L]
# LOS sanitize
epi[, los := as.numeric(los)]
epi[is.na(los) | los < 0, los := NA_real_]
# province sanitize: drop NA / non-BPS
epi[, prov := trimws(as.character(prov))]
epi[prov %in% c("","NA","0","00","99","98","97","96","95",NA), prov := NA]

A <- list()
## MAIN AND ADMISSION DIAGNOSIS SIDE BY SIDE: where the two fields put the same claims, and with which code the claims came in that only the
## main diagnosis puts on the list (chapter R = symptom or sign, chapter Z = observation, check-up or other contact)
if (VARIANT == "main") {
  xw <- sprintf("SELECT adm_yr AS yr, %1$s AS a, %1$s IN %3$s AS adm_on, %2$s IN %3$s AS main_on, \"PSTV15\"::numeric AS w, COALESCE(\"FKL48\",0)::numeric AS cost FROM inp WHERE adm_yr BETWEEN 2017 AND 2024",
                icd3('"FKL15A"'), icd3('"FKL17A"'), codes_sql)
  A$cross <- as.data.table(q(sprintf("SELECT yr, coalesce(adm_on,false) adm_on, coalesce(main_on,false) main_on, count(*)::int n, sum(w)::float8 epi_w, (sum(w*cost)/1e9)::float8 cost_b FROM (%s) x GROUP BY 1,2,3 ORDER BY 1,2,3", xw)))
  A$cross_adm <- as.data.table(q(sprintf("SELECT yr, coalesce(nullif(a,''),'none') adm_code, count(*)::int n, sum(w)::float8 epi_w, (sum(w*cost)/1e9)::float8 cost_b FROM (%s) x WHERE main_on AND NOT coalesce(adm_on,false) GROUP BY 1,2", xw)))
}
A$acsc <- acsc; A$variant <- VARIANT; A$built <- as.character(Sys.time())
A$acsc_map <- acsc_map
A$n_true_codes <- length(true_codes)
## The series starts in 2017: the sample is less complete in 2015 and 2016, and the admission diagnosis (FKL15A), needed for the comparison, is blank in
## every inpatient row of those two years.
A$years <- 2017:2024
A$LATEST <- 2024L

## ==========================================================================
## Province BPS code -> name + island
## ==========================================================================
prov_name <- c(
 "11"="Aceh","12"="Sumatera Utara","13"="Sumatera Barat","14"="Riau","15"="Jambi",
 "16"="Sumatera Selatan","17"="Bengkulu","18"="Lampung","19"="Kep. Bangka Belitung","21"="Kep. Riau",
 "31"="DKI Jakarta","32"="Jawa Barat","33"="Jawa Tengah","34"="DI Yogyakarta","35"="Jawa Timur",
 "36"="Banten","51"="Bali","52"="Nusa Tenggara Barat","53"="Nusa Tenggara Timur",
 "61"="Kalimantan Barat","62"="Kalimantan Tengah","63"="Kalimantan Selatan","64"="Kalimantan Timur","65"="Kalimantan Utara",
 "71"="Sulawesi Utara","72"="Sulawesi Tengah","73"="Sulawesi Selatan","74"="Sulawesi Tenggara","75"="Gorontalo","76"="Sulawesi Barat",
 "81"="Maluku","82"="Maluku Utara","91"="Papua Barat","94"="Papua")
prov_island <- function(p){
 fcase(
  p %in% c("11","12","13","14","15","16","17","18","19","21"),"Sumatera",
  p %in% c("31","32","33","34","35","36"),"Jawa",
  p %in% c("51","52","53"),"Bali-Nusa Tenggara",
  p %in% c("61","62","63","64","65"),"Kalimantan",
  p %in% c("71","72","73","74","75","76"),"Sulawesi",
  p %in% c("81","82","91","94","92","93","95","96"),"Maluku-Papua",
  default=NA_character_)
}
epi[, prov_nm := prov_name[prov]]
epi[, island := prov_island(prov)]
A$prov_name <- prov_name

## ==========================================================================
## DENOMINATOR: weighted reguler member population per year (for per-100k)
## ==========================================================================
## member_year is a cumulative snapshot label (string). Map each snapshot to a
## representative calendar year; use weighted member counts as the year denom.
denom_raw <- as.data.table(q("
  SELECT member_year AS my, SUM(COALESCE(\"PSTV15\",1))::numeric AS wpop, COUNT(*) AS n
  FROM reguler.member GROUP BY member_year ORDER BY member_year"))
denom_raw[, n := as.numeric(n)]
my_map <- c("2015-2016"=2015,"2017-2018"=2017,"2019-2020"=2019,
            "2021"=2021,"2022"=2022,"2023"=2023,"2024"=2024)
# interpolate weighted population to every calendar year 2015-2024 from snapshots
snap <- data.table(yr=as.integer(my_map[denom_raw$my]), wpop=denom_raw$wpop, n=denom_raw$n)[order(yr)]
allyr <- data.table(yr=2015:2024)
denom <- merge(allyr, snap, by="yr", all.x=TRUE)
denom[, wpop := approx(snap$yr, snap$wpop, xout=denom$yr, rule=2)$y]
denom[, n    := approx(snap$yr, snap$n,    xout=denom$yr, rule=2)$y]
A$denom <- denom
A$denom_snap <- snap
lg("denom years:", paste(denom$yr, collapse=","), "latest wpop:", round(denom[yr==2024,wpop]))

## ==========================================================================
## CORE AGGREGATES
## ==========================================================================
TR <- 1e12; MR <- 1e9  # triliun, miliar

## 1) Yearly: weighted episodes, weighted cost (miliar), cost/episode (juta)
yr_agg <- epi[, .(epi_w=sum(wcase), cost_b=sum(cost_w)/MR, n_raw=.N), by=yr][order(yr)]
yr_agg <- merge(yr_agg, denom[,.(yr,wpop)], by="yr", all.x=TRUE)
yr_agg[, rate100k := epi_w/wpop*1e5]
yr_agg[, cost_per_epi_juta := (cost_b*MR)/epi_w/1e6]
A$yr_agg <- yr_agg

## All-cause inpatient cost per year -> PPH share of inpatient spend
allri_agg <- as.data.table(q("
  SELECT yr, SUM(w) epi_w, SUM(cost*w)/1e9 cost_b FROM allri GROUP BY yr ORDER BY yr"))
allri_agg[, `:=`(epi_w=as.numeric(epi_w), cost_b=as.numeric(cost_b))]
share <- merge(yr_agg[,.(yr, pph_epi=epi_w, pph_cost_b=cost_b)],
               allri_agg[,.(yr, all_epi=epi_w, all_cost_b=cost_b)], by="yr")
share[, `:=`(epi_share=pph_epi/all_epi*100, cost_share=pph_cost_b/all_cost_b*100)]
A$share <- share

## 2) Lorenz / Gini of episode COST (the headline concentration metric)
gini_w <- function(x, w){
  o <- order(x); x <- x[o]; w <- w[o]
  W <- sum(w); cw <- cumsum(w)
  # cumulative population fraction at the MIDPOINT of each weighted group
  p <- (cw - w/2)/W
  xbar <- sum(w*x)/W
  # weighted Gini = 2/(W*xbar) * cov-like; standard weighted formula:
  G <- (2/(W*xbar)) * sum(w * x * p) - (1 + 1/W) * 0  # base
  # use the clean weighted covariance form:
  G <- sum(w*(2*cw - w)*x) / (W*sum(w*x)) - 1
  G
}
lorenz_pts <- function(x, w, npts=200){
  o <- order(x); x <- x[o]; w <- w[o]
  cw  <- cumsum(w)/sum(w)
  cxw <- cumsum(x*w)/sum(x*w)
  idx <- unique(round(seq(1, length(x), length.out=npts)))
  data.table(pop=c(0,cw[idx]), cost=c(0,cxw[idx]))
}
# overall lorenz on per-episode cost (each episode = one unit, weighted by PSTV15)
lz_all <- lorenz_pts(epi$cost, epi$wcase)
gini_all <- gini_w(epi$cost, epi$wcase)
A$lorenz_all <- lz_all
A$gini_all <- gini_all
lg("Gini (episode cost, weighted):", round(gini_all,3))

## Lorenz by year (latest vs early) for the trend
## The first year, the year with the fewest admissions, and the last year.
lz_yr <- rbindlist(lapply(c(2017,2021,2024), function(y){
  d <- epi[yr==y]; if(nrow(d)<10) return(NULL)
  p <- lorenz_pts(d$cost, d$wcase); p[, yr:=y]; p
}))
A$lorenz_yr <- lz_yr
gini_yr <- epi[, .(gini=gini_w(cost, wcase)), by=yr][order(yr)]
A$gini_yr <- gini_yr

## 3) Decile concentration table: share of spend in top decile, top 5%, top 1%
conc_share <- function(d){
  o <- order(-d$cost); cost <- d$cost[o]; w <- d$wcase[o]
  cw <- cumsum(w)/sum(w); cc <- cumsum(cost*w)/sum(cost*w)
  f <- approxfun(cw, cc, rule=2)
  data.table(
    top1   = f(0.01)*100,
    top5   = f(0.05)*100,
    top10  = f(0.10)*100,
    top20  = f(0.20)*100,
    bottom50 = (1 - f(0.50))*100  # share held by bottom 50% = 1 - share of top 50
  )
}
A$conc_overall <- conc_share(epi)
A$conc_latest  <- conc_share(epi[yr==2024])
# decile-of-cost table: split episodes into 10 weighted cost deciles, show spend share
dec_tab <- copy(epi)[order(cost)]
dec_tab[, cumw := cumsum(wcase)/sum(wcase)]
dec_tab[, decile := pmin(10L, as.integer(cumw*10)+1L)]
dec_summary <- dec_tab[, .(epi_w=sum(wcase), cost_b=sum(cost_w)/MR,
                           cost_per_epi_juta=sum(cost_w)/sum(wcase)/1e6), by=decile][order(decile)]
dec_summary[, cost_share := cost_b/sum(cost_b)*100]
dec_summary[, epi_share  := epi_w/sum(epi_w)*100]
A$dec_summary <- dec_summary

## 4) Pareto by CONDITION (disease_name): episodes, cost, cost/episode, cumulative cost share
cond <- epi[, .(epi_w=sum(wcase), cost_b=sum(cost_w)/MR, n_raw=.N,
                cost_per_epi_juta=sum(cost_w)/sum(wcase)/1e6,
                died=sum(died*wcase), los_med=median(los, na.rm=TRUE)),
            by=.(disease_name, acsc_type)][order(-cost_b)]
cond[, cfr := died/epi_w*100]
cond[, cost_share := cost_b/sum(cost_b)*100]
cond[, cum_cost_share := cumsum(cost_share)]
cond[, epi_share := epi_w/sum(epi_w)*100]
A$cond <- cond

## Pareto by ICD3 (code+name) - dx-level Pareto
icd_par <- epi[, .(epi_w=sum(wcase), n_raw=.N, cost_b=sum(cost_w)/MR,
                   cost_per_epi_juta=sum(cost_w)/sum(wcase)/1e6),
               by=.(dx3, disease_name, acsc_type)][order(-cost_b)]
icd_par[, cost_share := cost_b/sum(cost_b)*100]
icd_par[, cum_cost_share := cumsum(cost_share)]
A$icd_par <- icd_par

## Latest-year (2024) condition Pareto
cond24 <- epi[yr==2024, .(epi_w=sum(wcase), cost_b=sum(cost_w)/MR,
                          cost_per_epi_juta=sum(cost_w)/sum(wcase)/1e6,
                          died=sum(died*wcase)),
              by=.(disease_name, acsc_type)][order(-cost_b)]
cond24[, cost_share := cost_b/sum(cost_b)*100]
cond24[, cum_cost_share := cumsum(cost_share)]
cond24[, cfr := died/epi_w*100]
A$cond24 <- cond24

## 5) Cost per admission tail: high cost-per-admission INA-only conditions
##    (stroke I61, AMI I21, IHD I25 style). Rank conditions by cost/episode.
hicost <- epi[, .(epi_w=sum(wcase), n_raw=.N, cost_b=sum(cost_w)/MR,
                  cost_per_epi_juta=sum(cost_w)/sum(wcase)/1e6),
              by=.(dx3, disease_name)][epi_w >= quantile(epi[, sum(wcase), by=dx3]$V1, 0.0)][order(-cost_per_epi_juta)]
# keep conditions with meaningful volume (>=50 weighted episodes) for cost/adm ranking
vol <- epi[, .(epi_w=sum(wcase)), by=dx3]
hicost <- merge(hicost[,.(dx3,disease_name,cost_per_epi_juta,cost_b,epi_w,n_raw)], vol, by="dx3", suffixes=c("","_v"))
hicost <- hicost[n_raw >= 30][order(-cost_per_epi_juta)]
A$hicost <- hicost

## 6) Concentration by ACSC type (Acute / Chronic / Vaccine-preventable / Other)
by_type <- epi[, .(epi_w=sum(wcase), cost_b=sum(cost_w)/MR,
                   cost_per_epi_juta=sum(cost_w)/sum(wcase)/1e6, died=sum(died*wcase)),
               by=acsc_type][order(-cost_b)]
by_type[, cost_share := cost_b/sum(cost_b)*100]
by_type[, epi_share := epi_w/sum(epi_w)*100]
by_type[, cfr := died/epi_w*100]
A$by_type <- by_type
# type x year trend
type_yr <- epi[, .(cost_b=sum(cost_w)/MR, epi_w=sum(wcase)), by=.(yr, acsc_type)][order(yr)]
A$type_yr <- type_yr

## 7) Concentration by disease GROUP
by_group <- epi[, .(epi_w=sum(wcase), n_raw=.N, cost_b=sum(cost_w)/MR,
                    cost_per_epi_juta=sum(cost_w)/sum(wcase)/1e6, died=sum(died*wcase)),
                by=disease_group][order(-cost_b)]
by_group[, cost_share := cost_b/sum(cost_b)*100]
by_group[, cfr := died/epi_w*100]
A$by_group <- by_group

## 8) EQUITY: cost concentration by segment / PBI / kelas
by_seg <- epi[!is.na(seg_lab), .(epi_w=sum(wcase), cost_b=sum(cost_w)/MR,
                cost_per_epi_juta=sum(cost_w)/sum(wcase)/1e6), by=seg_lab][order(-cost_b)]
by_seg[, cost_share := cost_b/sum(cost_b)*100]
A$by_seg <- by_seg
by_pbi <- epi[!is.na(pbi), .(epi_w=sum(wcase), cost_b=sum(cost_w)/MR,
                cost_per_epi_juta=sum(cost_w)/sum(wcase)/1e6, gini=gini_w(cost,wcase)), by=pbi]
A$by_pbi <- by_pbi
by_kelas <- epi[, .(epi_w=sum(wcase), cost_b=sum(cost_w)/MR,
                cost_per_epi_juta=sum(cost_w)/sum(wcase)/1e6), by=kelas_lab][order(-cost_b)]
by_kelas[, cost_share := cost_b/sum(cost_b)*100]
A$by_kelas <- by_kelas

## 9) AGE / SEX concentration
by_age <- epi[!is.na(agegrp), .(epi_w=sum(wcase), cost_b=sum(cost_w)/MR,
               cost_per_epi_juta=sum(cost_w)/sum(wcase)/1e6, died=sum(died*wcase)), by=agegrp]
by_age <- by_age[order(factor(agegrp, levels=agl))]
by_age[, cost_share := cost_b/sum(cost_b)*100]
by_age[, cfr := died/epi_w*100]
A$by_age <- by_age
by_sex <- epi[!is.na(sex_lab), .(epi_w=sum(wcase), cost_b=sum(cost_w)/MR,
               cost_per_epi_juta=sum(cost_w)/sum(wcase)/1e6), by=sex_lab]
by_sex[, cost_share := cost_b/sum(cost_b)*100]
A$by_sex <- by_sex
# age x type heat
age_type <- epi[!is.na(agegrp), .(cost_b=sum(cost_w)/MR), by=.(agegrp, acsc_type)]
A$age_type <- age_type

## 10) GEOGRAPHY: province cost, per-100k, cost/episode, gini per province
by_prov <- epi[!is.na(prov_nm), .(epi_w=sum(wcase), cost_b=sum(cost_w)/MR,
                cost_per_epi_juta=sum(cost_w)/sum(wcase)/1e6, died=sum(died*wcase)),
               by=.(prov, prov_nm, island)][order(-cost_b)]
# per-100k: need province denom (member weighted by prov)
prov_denom <- as.data.table(q("
  SELECT left(trim(\"PSTV10\"::text),2) AS prov, SUM(COALESCE(\"PSTV15\",1))::numeric AS wpop
  FROM reguler.member WHERE member_year='2024' GROUP BY 1"))
prov_denom[, prov := trimws(as.character(prov))]
by_prov <- merge(by_prov, prov_denom, by="prov", all.x=TRUE)
by_prov[, rate100k := epi_w/wpop*1e5]
by_prov[, cfr := died/epi_w*100]
A$by_prov <- by_prov
by_island <- epi[!is.na(island), .(epi_w=sum(wcase), cost_b=sum(cost_w)/MR,
                cost_per_epi_juta=sum(cost_w)/sum(wcase)/1e6), by=island][order(-cost_b)]
by_island[, cost_share := cost_b/sum(cost_b)*100]
A$by_island <- by_island

## 11) Ownership of facility (where catastrophic PPH spend lands)
own_lab <- function(x) fcase(
  x=="9","Swasta", x %in% c("1","2","3","4","5","6","7","8"),"Pemerintah", default="Lainnya")
epi[, own := own_lab(as.character(ownership))]
by_own <- epi[, .(epi_w=sum(wcase), cost_b=sum(cost_w)/MR,
               cost_per_epi_juta=sum(cost_w)/sum(wcase)/1e6), by=own][order(-cost_b)]
by_own[, cost_share := cost_b/sum(cost_b)*100]
A$by_own <- by_own

## 12) MARGINAL PREVENTION framing: rank conditions by total avoidable spend
##     AND by cost-per-episode, to identify "high-volume cheap" vs "low-volume
##     catastrophic". Quadrant data: x=epi_w (volume), y=cost_per_epi (severity),
##     size=cost_b. This is the where-marginal-prevention-averts-most-cost view.
quad <- cond[epi_w >= 20, .(disease_name, acsc_type, epi_w, cost_per_epi_juta, cost_b, cost_share)]
A$quad <- quad

## 13) Top INA-CBG groups by spend (cost driver detail)
by_inacbg <- epi[!is.na(inacbg) & inacbg!="", .(epi_w=sum(wcase), cost_b=sum(cost_w)/MR,
                  cost_per_epi_juta=sum(cost_w)/sum(wcase)/1e6), by=inacbg][order(-cost_b)][1:25]
A$by_inacbg <- by_inacbg

## 14) Catastrophic threshold analysis: define catastrophic = top-decile cost
##     episode (per-episode cost above the weighted 90th pct). Profile them.
cost_p90 <- as.numeric(Hmisc_wtd_q <- {
  o <- order(epi$cost); cc <- epi$cost[o]; w <- epi$wcase[o]
  cw <- cumsum(w)/sum(w); approx(cw, cc, xout=0.90, rule=2)$y
})
epi[, catastrophic := as.integer(cost >= cost_p90)]
A$cost_p90 <- cost_p90
cat_profile <- epi[, .(
  share_epi = sum(wcase[catastrophic==1])/sum(wcase)*100,
  share_cost = sum(cost_w[catastrophic==1])/sum(cost_w)*100,
  n_cat = sum(wcase[catastrophic==1])), by=yr][order(yr)]
A$cat_profile <- cat_profile
# catastrophic episodes by condition
cat_cond <- epi[catastrophic==1, .(cost_b=sum(cost_w)/MR, epi_w=sum(wcase)),
                by=.(disease_name, acsc_type)][order(-cost_b)][1:15]
A$cat_cond <- cat_cond

## 15) Summary headline numbers
hl <- list(
  n_true_codes = length(true_codes),
  total_epi_w  = sum(epi$wcase),
  total_cost_b = sum(epi$cost_w)/MR,
  total_cost_t = sum(epi$cost_w)/TR,
  gini = gini_all,
  top10_share  = A$conc_overall$top10,
  top5_share   = A$conc_overall$top5,
  top1_share   = A$conc_overall$top1,
  cost_per_epi_juta = sum(epi$cost_w)/sum(epi$wcase)/1e6,
  cost_share_of_inpatient_latest = share[yr==2024, cost_share],
  epi_share_of_inpatient_latest  = share[yr==2024, epi_share],
  cost_2024_b = yr_agg[yr==2024, cost_b],
  epi_2024_w  = yr_agg[yr==2024, epi_w],
  top_cond = cond$disease_name[1],
  top_cond_share = cond$cost_share[1],
  hicost_top = hicost$disease_name[1],
  hicost_top_perepi = hicost$cost_per_epi_juta[1],
  chronic_cost_share = by_type[acsc_type=="Chronic", cost_share],
  acute_cost_share = by_type[acsc_type=="Acute", cost_share]
)
A$hl <- hl
lg("HL total_cost_b:", round(hl$total_cost_b,1), "gini:", round(hl$gini,3),
   "top10_share:", round(hl$top10_share,1))

saveRDS(epi, file.path(LOCAL, paste0("epi_", VARIANT, ".rds")))        # rows of single admissions: closed folder only
saveRDS(A, file.path(OUT, if (VARIANT == "main") "pph_cost_aggregates.rds" else paste0("pph_cost_aggregates_", VARIANT, ".rds")))
lg("SAVED aggregates. DONE.")
cat("ENGINE DONE. total cost (miliar):", round(hl$total_cost_b,1),
    "| Gini:", round(hl$gini,3), "| top10 cost share:", round(hl$top10_share,1), "%\n")
dbDisconnect(con)
