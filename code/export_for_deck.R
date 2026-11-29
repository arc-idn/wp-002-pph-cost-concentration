## Export the aggregate elements the deck needs as CSV, so the deck reads the SAME bundle
## the report reads and the two cannot disagree.
suppressPackageStartupMessages({library(data.table); library(jsonlite)})
A <- readRDS("pph_cost_aggregates.rds")
fix64 <- function(x){ if(is.data.frame(x)){ x[] <- lapply(x, function(c) if(inherits(c,"integer64")) as.numeric(c) else c); x }
  else if(is.list(x)) lapply(x, fix64) else if(inherits(x,"integer64")) as.numeric(x) else x }
A <- fix64(A)
D <- "deck_data"; if(!dir.exists(D)) dir.create(D)
for (n in c("yr_agg","share","lorenz_all","gini_yr","dec_summary","cond","icd_par","icd_par_ex",
            "by_type","type_yr","by_group","by_seg","by_age","by_sex","by_island","by_own",
            "by_prov","by_inacbg","quad","cat_profile","hicost","conc_overall","conc_latest","acsc_map"))
  if (!is.null(A[[n]])) fwrite(as.data.table(A[[n]]), file.path(D, paste0(n, ".csv")))
hl <- A$hl; hl$z03_share_of_total <- A$z03$share_of_total; hl$z03_share_of_chd <- A$z03$share_of_chd
hl$cost_p90 <- A$cost_p90
write_json(hl, file.path(D, "_headline.json"), auto_unbox=TRUE, pretty=TRUE)
## the depth tables travel to the deck too, so the slides and the report read the same numbers
for (f in list.files("depth", pattern = "[.](csv|json)$", full.names = TRUE))
  file.copy(f, file.path(D, basename(f)), overwrite = TRUE)
cat("exported", length(list.files(D)), "files\n")
