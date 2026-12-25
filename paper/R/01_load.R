## Step 1 of both documents: load the summary tables that the engines wrote (engine_pph_cost.R in two variants, engine_depth.R, engine_depth2.R,
## engine_adjust.R). They hold aggregates only; rows of single admissions never enter this folder.
suppressPackageStartupMessages({
  for (p in c("bit64","data.table","dplyr","tidyr","stringr","forcats","ggplot2","scales","patchwork","ggrepel","gt","writexl","svglite","jsonlite"))
    library(p, character.only = TRUE)
})
BUNDLE <- "pph_cost_aggregates.rds"; stopifnot(file.exists(BUNDLE))
BUNDLE_MD5 <- tryCatch(unname(tools::md5sum(BUNDLE)), error = function(e) "na")
A <- readRDS(BUNDLE)
stopifnot(is.null(A$epi), identical(A$variant, "main"))
B <- readRDS("pph_cost_aggregates_admdx.rds"); stopifnot(is.null(B$epi), identical(B$variant, "admdx"))   # the same codes by admission diagnosis
fix64 <- function(x) {
  if (is.data.frame(x)) { x[] <- lapply(x, function(c) if (inherits(c, "integer64")) as.numeric(c) else c); x }
  else if (is.list(x)) lapply(x, fix64)
  else if (inherits(x, "integer64")) as.numeric(x) else x
}
A <- fix64(A); B <- fix64(B)
hl <- A$hl
OUT_DIR <- "outputs"; if (!dir.exists(OUT_DIR)) dir.create(OUT_DIR)
DEPTH <- "depth"
## Category labels arrive from the claims data in Indonesian or with hyphen-like dashes. Translate once, here.
ID2EN <- c("Laki-laki" = "Male", "Perempuan" = "Female", "Pemerintah" = "Government", "Swasta" = "Private",
           "Kelas I" = "Class I", "Kelas II" = "Class II", "Kelas III" = "Class III",
           "PBPU (mandiri)" = "PBPU, self-paying", "Bukan Pekerja" = "Non-worker", "PPU" = "PPU, salaried",
           "PBI APBN" = "PBI, national budget", "PBI APBD" = "PBI, provincial budget", "Missing" = "Not recorded", "ACSC type" = "Condition type",
           # names of conditions: Indonesian words and misspellings of the list
           "Syphillis" = "Syphilis", "Other sexually transmitted infections (sifilis stadium awal, gonore)" = "Other sexually transmitted infections (such as gonorrhoea)",
           "Other infections specific to the perinatal period (Mastitis infektif neonatal, Neonatal conjunctivitis, infeksi neonatal, dll.)" = "Other infections specific to the perinatal period (such as neonatal mastitis and conjunctivitis)",
           "Hypertension & Hypertensive disease" = "Hypertensive disease", "Iron-deficiency anemia" = "Iron-deficiency anaemia", "Hypoglycemia" = "Hypoglycaemia", "Septicemia" = "Septicaemia",
           "Gastro oesophageal reflux & Dyspepsia" = "Gastro-oesophageal reflux and dyspepsia",
           # island groups and provinces in English
           "Jawa" = "Java", "Sumatera" = "Sumatra", "Bali-Nusa Tenggara" = "Bali and Nusa Tenggara", "Maluku-Papua" = "Maluku and Papua",
           "Sumatera Utara" = "North Sumatra", "Sumatera Barat" = "West Sumatra", "Sumatera Selatan" = "South Sumatra", "Kep. Bangka Belitung" = "Bangka Belitung Islands", "Kep. Riau" = "Riau Islands",
           "DKI Jakarta" = "Jakarta", "Jawa Barat" = "West Java", "Jawa Tengah" = "Central Java", "DI Yogyakarta" = "Yogyakarta", "Jawa Timur" = "East Java", "Nusa Tenggara Barat" = "West Nusa Tenggara",
           "Nusa Tenggara Timur" = "East Nusa Tenggara", "Kalimantan Barat" = "West Kalimantan", "Kalimantan Tengah" = "Central Kalimantan", "Kalimantan Selatan" = "South Kalimantan",
           "Kalimantan Timur" = "East Kalimantan", "Kalimantan Utara" = "North Kalimantan", "Sulawesi Utara" = "North Sulawesi", "Sulawesi Tengah" = "Central Sulawesi", "Sulawesi Selatan" = "South Sulawesi",
           "Sulawesi Tenggara" = "Southeast Sulawesi", "Sulawesi Barat" = "West Sulawesi", "Maluku Utara" = "North Maluku", "Papua Barat" = "West Papua",
           # short names of the disease groups of the list
           "Hypertension & cardiovascular disease" = "Hypertension and cardiovascular", "Respiratory (pneumonia, COPD, asthma)" = "Respiratory", "Gastrointestinal (ulcer, gastroenteritis)" = "Gastrointestinal",
           "Diabetes & complications" = "Diabetes", "Other Infection or Inflammation" = "Other infection or inflammation", "Infection" = "Dengue and other infection", "Skin & soft tissue infections" = "Skin and soft tissue",
           "Neurological (epilepsy, migraine)" = "Neurological", "Sexually transmitted & parasitic diseases" = "Sexually transmitted and parasitic",
           "Symptoms, signs and abnormal clinical and laboratory findings, not elsewhere classified" = "Symptoms and signs", "Malnutrition & nutritional deficiencies" = "Nutritional", "Maternal conditions" = "Maternal",
           "Musculoskeletal (avoidable)" = "Musculoskeletal", "Rare conditions (avoidable)" = "Rare conditions", "Mental health (avoidable)" = "Mental health", "Helminth & Parasitic" = "Helminth and parasitic",
           "Diseases of the blood" = "Blood", "Urinary tract infections" = "Kidney and urinary tract", "Urinary" = "Nephrotic syndrome")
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
A <- lapply(A, relab); B <- lapply(B, relab)
dp <- function(n) relab(read.csv(file.path(DEPTH, paste0(n, ".csv")), stringsAsFactors = FALSE))
DN  <- jsonlite::fromJSON(file.path(DEPTH, "_depth_numbers.json"))
DN2 <- jsonlite::fromJSON(file.path(DEPTH, "_depth2_numbers.json"))
XL <- list()
