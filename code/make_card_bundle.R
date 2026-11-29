## Build the bundle that goes ON THE CARD.
##
## The working bundle contains `epi`, 386,184 row-level admission records carrying a person
## identifier, a household identifier, an exact date of birth and a kabupaten. That is
## re-identifiable individual health data and must not leave the source analysis folder. The
## report never reads `epi`; it was loaded and unused. The card bundle therefore drops it.
##
## Every other element is already an aggregate, and this script asserts that rather than
## assuming it: nothing on the card may carry an identifying column or be row-level.
A <- readRDS("pph_cost_aggregates.rds")
ID  <- c("pid","hh","dob","nik","name","nama","kab")
A$epi <- NULL

bad <- character()
for (n in names(A)) {
  x <- A[[n]]
  if (is.data.frame(x)) {
    if (length(intersect(tolower(names(x)), ID))) bad <- c(bad, paste0(n, " (identifying column)"))
    if (nrow(x) > 5000) bad <- c(bad, paste0(n, " (", nrow(x), " rows, row-level)"))
  }
}
if (length(bad)) stop("card bundle still carries: ", paste(bad, collapse="; "))

saveRDS(A, "pph_cost_aggregates_card.rds")
cat("card bundle written:", round(file.size("pph_cost_aggregates_card.rds")/1e6, 2), "MB,",
    length(A), "elements, no identifying columns, no row-level table\n")
