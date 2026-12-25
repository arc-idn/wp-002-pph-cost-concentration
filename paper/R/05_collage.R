## The five figures of the article. arc_collage() (R/arc_collage.R) joins the panels of one figure at render time, letters them A, B, C ... and draws the
## figure at its printed size (180 mm wide, SVG and PNG in figures/collage/). Nothing here computes a value.
## Reads the objects of R/01_load.R and R/03_text_helpers.R and those prepared in the first chunk of the Results.

source(file.path("R", "arc_collage.R"))
collage <- function(...) arc_collage(..., formats = c("svg", "png"))   # the page shows the SVG (vector text for the print layer)
TS <- 2.6                                                               # value labels at 7.4 pt
pth <- function(legend = "none") th(8, legend) + ggplot2::theme(axis.title.y = ggplot2::element_text(margin = ggplot2::margin(r = 6)))                          # panel theme: 8 pt type
wrap_lab <- function(w) function(x) vapply(x, function(s) paste(strwrap(s, w), collapse = "\n"), "")
leg_rows <- function(n = 1) list(guides(fill = guide_legend(nrow = n), colour = guide_legend(nrow = n)),
  theme(legend.position = "top", legend.justification = "left", legend.location = "plot",
        legend.key.width = grid::unit(9, "pt"), legend.key.height = grid::unit(7, "pt"),
        legend.margin = margin(0, 0, 0, 0), legend.box.margin = margin(0, 0, -4, 0)))
# each panel keeps its own plot area: without this, patchwork lines up the plot areas of a column, and a panel with long
# category labels pushes the panel below it to the right
fr <- function(p) patchwork::free(p)
one_line <- function(w) function(x) stringr::str_trunc(x, w)
# shorter names for five long condition names, used only for the panel labels; the tables keep the full names
SHORT <- c("Acute rheumatic fever & Rheumatic heart diseases" = "Rheumatic fever & heart disease",
           "Gastro-oesophageal reflux and dyspepsia" = "Reflux & dyspepsia",
           "Hypertension & Hypertensive disease" = "Hypertensive disease", "Urinary tract infection / Pyelonephritis" = "Urinary tract infection",
           "Convulsion and epilepsy; grand mal status and other epileptic convulsions" = "Convulsion and epilepsy",
           "Chronic obstructive pulmonary disease & Bronchiectasis" = "COPD & bronchiectasis")
short_name <- function(x) ifelse(x %in% names(SHORT), SHORT[x], x)
# a figure with its legend on top aligns the legend with the left edge of the figure, so a long legend never runs past
# the 180 mm width (the supplementary figures use this too)
th <- function(b = 10, legend = "bottom") {
  t <- theme_arc(b) + ggplot2::theme(legend.position = legend)
  if (identical(legend, "top")) t + ggplot2::theme(legend.justification = "left", legend.location = "plot") else t
}

# ---- Figure 1 (questions 1, 2 and 9): concentration across admissions, over time and per patient ------------------------------------------
p_lorenz <- function() {             # the pooled Lorenz curve with the Gini coefficient
  lz <- as.data.table(A$lorenz_all)
  ggplot(lz, aes(pop, cost)) + geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = GREY) +
    geom_area(fill = NAVY, alpha = .12) + geom_line(colour = NAVY, linewidth = 1) +
    annotate("text", x = .28, y = .80, label = sprintf("Gini = %s", rb(hl$gini, 3)), family = "Open Sans", colour = NAVY, size = 3.2, fontface = "bold") +
    scale_x_continuous(labels = percent_format(accuracy = 1), expand = c(0, 0)) +
    scale_y_continuous(labels = percent_format(accuracy = 1), expand = c(0, 0)) +
    labs(x = "Cumulative share of preventable admissions", y = "Cumulative share of spending") + pth()
}
p_gini_yr <- function() {            # the Gini coefficient by year
  ggplot(gyr, aes(yr, gini)) + geom_line(colour = NAVY, linewidth = 1) + geom_point(colour = NAVY, size = 2) +
    geom_text(aes(label = rb(gini, 2)), vjust = -1, size = TS, colour = NAVY) +
    scale_x_continuous(breaks = A$years, labels = function(x) yrlab(x)) +
    scale_y_continuous(expand = expansion(mult = c(.05, .15))) + expand_limits(y = 0) +
    labs(x = "Year (last two digits)", y = "Gini coefficient of admission cost") + pth()
}
p_topshare <- function() {           # spending shares of the costliest admissions
  dd <- data.table(grp = factor(c("Top 1%", "Top 5%", "Top 10%", "Top 20%"), levels = c("Top 1%", "Top 5%", "Top 10%", "Top 20%")),
                   All = c(co$top1, co$top5, co$top10, co$top20), Y2024 = c(cl$top1, cl$top5, cl$top10, cl$top20))
  dm <- melt(dd, id.vars = "grp", variable.name = "periode", value.name = "share")
  dm[, periode := factor(periode, levels = c("All", "Y2024"), labels = c("2017 to 2024", "2024"))]
  ggplot(dm, aes(grp, share, fill = periode)) + geom_col(position = position_dodge(.9), width = .86) +
    geom_text(aes(label = pct(share)), position = position_dodge(.9), vjust = -0.3, size = TS) +
    scale_fill_manual(values = c("2017 to 2024" = NAVY, "2024" = AMBER), name = NULL) +
    scale_y_continuous(expand = expansion(mult = c(0, .14))) + expand_limits(y = 0) +
    labs(x = NULL, y = "Share of preventable spending") + pth() + leg_rows(1)
}
p_decile <- function() {             # spending by admission cost decile
  ggplot(ds, aes(factor(decile), cost_share)) + geom_col(aes(fill = cost_share), width = .78) +
    geom_text(aes(label = pct(cost_share)), vjust = -0.3, size = 2.5, colour = "#374151") +
    scale_fill_gradient(low = TINT, high = NAVY, guide = "none") +
    scale_y_continuous(expand = expansion(mult = c(0, .12))) + expand_limits(y = 0) +
    labs(x = "Admission cost decile (1 cheapest, 10 costliest)", y = "Share of preventable spending") + pth()
}
fig_concentration <- function() collage(lapply(list(p_lorenz(), p_gini_yr(), p_topshare(), p_decile(), p_unit_lorenz()), fr),
  titles = c("Lorenz curve, 2017 to 2024", "Gini coefficient by year", "Spending share of the costliest admissions",
             "Share of spending by cost decile", "Lorenz curves for admissions and patients"), name = "fig-concentration")

# ---- Figure 2 (questions 3 and 4): the conditions and condition types that carry the spending -------------------------------
p_pareto_cond <- function() {        # the 15 conditions with the largest spending
  cd15 <- cd[1:15]; cd15[, dn := factor(short_name(disease_name), levels = rev(short_name(disease_name)))]
  ggplot(cd15, aes(dn, cost_b, fill = acsc_type)) + geom_col(width = .74) +
    geom_text(aes(label = rb(cost_b, 0)), hjust = -0.12, size = TS, colour = "#374151") +
    scale_fill_manual(values = TYPE_COLS, name = NULL) + scale_x_discrete(labels = one_line(32)) +
    scale_y_continuous(labels = label_comma(), breaks = c(0, 15000, 30000), expand = expansion(mult = c(0, .34))) + expand_limits(y = 0) + coord_flip() +
    labs(x = NULL, y = "Spending, Rp billion") + pth() + leg_rows(1) + theme(axis.text.y = element_text(size = 7.4))
}
code_name <- function(x) { T0 <- setNames(A$acsc$title, A$acsc$icd3); n <- c(I08 = "Multiple valve diseases", J96 = "Respiratory failure", J16 = "Pneumonia, other organisms", I23 = "Complications after infarction", I62 = "Other brain haemorrhage",
  I25 = "Chronic ischaemic heart disease", J15 = "Bacterial pneumonia", A17 = "TB of the nervous system", I73 = "Peripheral vascular disease", B20 = "HIV disease", I21 = "Acute myocardial infarction", H04 = "Lacrimal system disorders",
  I60 = "Subarachnoid haemorrhage", I61 = "Intracerebral haemorrhage", I05 = "Rheumatic mitral disease"); paste0(x, ", ", ifelse(x %in% names(n), n[x], stringr::str_trunc(T0[x], 30))) }
p_hicost <- function() {             # the 15 codes with the highest cost per admission
  h <- copy(hc18); h[, lab := code_name(dx3)]; h[, acsc_type := setNames(A$acsc$acsc_type, A$acsc$icd3)[dx3]]; h[, lab := factor(lab, levels = rev(lab))]
  ggplot(h, aes(lab, cost_per_epi_juta)) + geom_col(aes(fill = acsc_type), width = .76) + scale_fill_manual(values = TYPE_COLS, guide = "none") +
    geom_text(aes(label = rb(cost_per_epi_juta, 1)), hjust = -0.12, size = TS, colour = "#374151") +
    scale_y_continuous(expand = expansion(mult = c(0, .26))) + expand_limits(y = 0) + coord_flip() +
    labs(x = NULL, y = "Cost per admission, Rp million") + pth() + theme(axis.text.y = element_text(size = 7.4))
}
p_type_share <- function() {         # share of spending by condition type
  b <- copy(bt); b[, lab := factor(acsc_type, levels = acsc_type[order(-cost_b)])]
  ggplot(b, aes(lab, cost_share, fill = acsc_type)) + geom_col(width = .62) +
    geom_text(aes(label = pct(cost_share)), vjust = -0.3, size = TS, colour = "#374151") +
    scale_fill_manual(values = TYPE_COLS, guide = "none") + scale_x_discrete(labels = function(x) sub("-", "-\n", x, fixed = TRUE)) +
    scale_y_continuous(expand = expansion(mult = c(0, .12))) + expand_limits(y = 0) +
    labs(x = NULL, y = "Share of preventable spending") + pth()
}
p_type_trend <- function() {         # spending by condition type and year
  ggplot(typ, aes(yr, cost_b, colour = acsc_type)) + geom_line(linewidth = .9) + geom_point(size = 1.6) +
    scale_colour_manual(values = TYPE_COLS, name = NULL) +
    scale_x_continuous(breaks = A$years, labels = function(x) yrlab(x)) +
    scale_y_continuous(labels = label_comma(), expand = expansion(mult = c(0, .08))) + expand_limits(y = 0) +
    labs(x = "Year (last two digits)", y = "Spending, Rp billion") + pth() + leg_rows(2)
}
fig_conditions <- function() collage(lapply(list(p_pareto_cond(), p_hicost(), p_type_share(), p_type_trend()), fr),
  titles = c("The 15 conditions with the highest spending", "The 15 codes with the highest cost per admission",
             "Share of spending by condition type", "Spending by condition type and year"), name = "fig-conditions")

# ---- Figure 3 (question 5): volume, cost per admission, severity and length of stay ---------------------------------------
p_quadrant <- function() {           # the targeting map of the 30 conditions with the largest spending; the 12 largest and the dearest carry their names
  q <- copy(qd)[, nm := short_name(disease_name)]; lab <- unique(rbind(q[order(-cost_b)][1:12], q[order(-cost_per_epi_juta)][1:2]))
  ggplot(q, aes(epi_w, cost_per_epi_juta)) + geom_point(aes(size = cost_b, colour = acsc_type), alpha = .62) +
    ggrepel::geom_text_repel(data = lab, aes(label = nm), size = TS, colour = "#374151", family = "Open Sans", seed = 11, max.overlaps = Inf, box.padding = .55, point.padding = .3,
                             min.segment.length = 0, segment.colour = "#6B7280", segment.size = .3, force = 8, max.time = 4, max.iter = 2e5) +
    scale_x_log10(labels = label_comma(), expand = expansion(mult = c(.06, .14))) + scale_y_log10(breaks = c(2, 5, 10, 20), limits = c(1.4, 40)) +
    scale_size_continuous(range = c(1.5, 7.5), guide = "none") + scale_colour_manual(values = TYPE_COLS, name = NULL) +
    labs(x = "Weighted admission volume, logarithmic scale", y = "Cost per admission, Rp million") + pth() + leg_rows(1)
}
p_sev_share <- function() {          # admissions and spending by recorded severity
  d <- melt(sv1[, .(severity, `Share of admissions` = pct_epi, `Share of spending` = pct_cost)], id.vars = "severity")
  d[, severity := factor(severity, levels = c("Mild", "Moderate", "Severe", "Not stated"))]
  ggplot(d, aes(severity, value, fill = variable)) + geom_col(position = position_dodge(width = .78), width = .72) +
    geom_text(aes(label = pct(value, 0)), position = position_dodge(width = .78), vjust = -0.5, size = TS, colour = "#374151") +
    scale_fill_manual(values = c(`Share of admissions` = GREY, `Share of spending` = NAVY), name = NULL) +
    scale_y_continuous(expand = expansion(mult = c(0, .14))) + labs(x = NULL, y = "Per cent") + pth() + leg_rows(1)
}
p_sev_type <- function() {           # cost per admission by severity within condition type
  d <- sv2[!is.na(cost_per_epi) & severity != "Not stated"]; d[, severity := factor(severity, levels = c("Mild", "Moderate", "Severe"))]
  ggplot(d, aes(severity, cost_per_epi, fill = acsc_type)) + geom_col(position = position_dodge(width = .8), width = .74) +
    scale_fill_manual(values = TYPE_COLS, name = NULL) + labs(x = NULL, y = "Rp million per admission") + pth() + leg_rows(1)
}
p_los <- function() {                # cost per admission and per bed-day by length of stay
  d <- melt(lc[, .(los_band, `Cost per admission` = cost_per_epi, `Cost per bed-day` = cost_per_bedday_juta)], id.vars = "los_band")
  d[, los_band := factor(los_band, levels = lc$los_band)]
  d[, los_band := factor(los_band, levels = rev(lc$los_band))]
  ggplot(d, aes(los_band, value, fill = variable)) + geom_col(width = .74) + coord_flip() +
    facet_wrap(~variable, scales = "free_x") + scale_fill_manual(values = c(`Cost per admission` = NAVY, `Cost per bed-day` = BLUE), guide = "none") +
    labs(x = "Length of stay, days", y = "Rp million") + pth() + theme(strip.text = element_text(size = 8))
}
p_bedday_ward <- function() {        # cost per bed-day by ward class within condition type
  d <- bdt[!is.na(cost_per_bedday_juta) & kelas_lab != "Not recorded"]
  ggplot(d, aes(kelas_lab, cost_per_bedday_juta, fill = acsc_type)) + geom_col(position = position_dodge(width = .8), width = .74) +
    scale_fill_manual(values = TYPE_COLS, name = NULL) + scale_x_discrete(labels = wrap_lab(9)) +
    labs(x = NULL, y = "Rp million per bed-day") + pth() + leg_rows(1)
}
fig_priorities <- function() collage(lapply(list(p_quadrant(), p_sev_share(), p_sev_type(), p_los(), p_bedday_ward()), fr),
  titles = c("Targeting map of admission volume vs cost per admission", "Admissions and spending by recorded severity",
             "Cost per admission by severity and condition type", "Cost by length of stay", "Cost per bed-day by ward class"),
  name = "fig-priorities")

# ---- Figure 4 (question 6): the sources of spending growth ----------------------------------------------------------------
p_shift <- function() {              # the shift-share split of the change in spending
  d <- ss[3:6]; lv <- sub(", Rp billion", "", d$component); lv <- sub(" +Rp billion$", "", lv); lv <- unname(c("Total change" = "Total change", "Attributable to episode volume" = "More admissions", "Attributable to cost per episode" = "Higher cost per admission", "Interaction" = "Interaction")[lv]); stopifnot(!anyNA(lv))
  d[, component := factor(lv, levels = rev(lv))]
  ggplot(d, aes(component, value, fill = component)) + geom_col(width = .62) + coord_flip() +
    geom_text(aes(label = rb(value, 0)), hjust = -0.08, size = TS, colour = "#374151") +
    scale_fill_manual(values = c(`Total change` = "#6B7280", `More admissions` = NAVY, `Higher cost per admission` = AMBER, Interaction = GREY), guide = "none") + scale_y_continuous(labels = label_comma(), expand = expansion(mult = c(0, .12))) +
    labs(x = NULL, y = "Rp billion") + pth()
}
p_trend_cost <- function() {         # spending by year
  ggplot(ya, aes(yr, cost_b)) + geom_col(fill = "#6B7280", width = .68) +
    # the labels run up the inside of each bar: eight five-digit labels side by side do not fit at half the text width
    geom_text(aes(label = ri(cost_b)), angle = 90, hjust = 1.12, size = TS, colour = "white") +
    scale_x_continuous(breaks = A$years, labels = function(x) yrlab(x)) +
    scale_y_continuous(labels = label_comma(), expand = expansion(mult = c(0, .06))) +
    labs(x = "Year (last two digits)", y = "Rp billion") + pth()
}
p_trend_epi <- function() {          # admissions by year
  ggplot(ya, aes(yr, epi_w)) + geom_area(fill = NAVY, alpha = .18) + geom_line(colour = NAVY, linewidth = 1) +
    geom_point(colour = NAVY, size = 2) +
    scale_x_continuous(breaks = A$years, labels = function(x) yrlab(x)) +
    scale_y_continuous(labels = label_comma(), expand = expansion(mult = c(0, .10))) + expand_limits(y = 0) +
    labs(x = "Year (last two digits)", y = "Admissions, weighted") + pth()
}
p_trend_cpe <- function() {          # cost per admission by year
  ggplot(ya, aes(yr, cost_per_epi_juta)) + geom_col(fill = AMBER, width = .68) +
    geom_text(aes(label = rb(cost_per_epi_juta, 1)), vjust = -0.4, size = TS, colour = "#374151") +
    scale_x_continuous(breaks = A$years, labels = function(x) yrlab(x)) +
    scale_y_continuous(expand = expansion(mult = c(0, .12))) + expand_limits(y = 0) +
    labs(x = "Year (last two digits)", y = "Rp million") + pth()
}
p_group_decomp <- function() {       # growth in the eight largest disease groups split into volume, unit cost and interaction
  d <- melt(gdd[1:8, .(disease_group, Volume = volume_b, `Unit cost` = price_b, Interaction = inter_b)], id.vars = "disease_group")
  ord <- gdd[1:8][order(change_b), disease_group]
  d[, disease_group := factor(disease_group, levels = ord)]
  ggplot(d, aes(disease_group, value, fill = variable)) + geom_col(position = position_dodge(width = .8), width = .76) + coord_flip() +
    scale_fill_manual(values = c(Volume = NAVY, `Unit cost` = AMBER, Interaction = GREY), name = NULL) + geom_hline(yintercept = 0, colour = "black") +
    scale_x_discrete(labels = wrap_lab(28)) + scale_y_continuous(labels = label_comma(), n.breaks = 4) +
    labs(x = NULL, y = "Rp billion") + pth() + leg_rows(1)
}
fig_growth <- function() collage(lapply(list(p_shift(), p_trend_cost(), p_trend_epi(), p_trend_cpe(), p_group_decomp()), fr),
  titles = c("Sources of spending change from first to last year", "Spending by year", "Admissions by year",
             "Cost per admission by year", "Sources of change by disease group"), name = "fig-growth")

# ---- Figure 5 (questions 7 and 8): where the concentration lies and whether it holds; panel E of Figure 1 answers question 9 ----------------------------------------
p_gini_decomp <- function() {        # between, within and overlap components by classification
  d <- melt(gdc[, .(stratifier, Between = between, Within = within, Overlap = residual)], id.vars = "stratifier")
  d[, stratifier := factor(stratifier, levels = gdc[order(pct_between), stratifier])]
  ggplot(d, aes(stratifier, value, fill = variable)) + geom_col(position = position_dodge(width = .8), width = .74) + coord_flip() +
    scale_fill_manual(values = c(Between = NAVY, Within = BLUE, Overlap = GREY), name = NULL) + geom_hline(yintercept = 0, colour = "black") +
    labs(x = NULL, y = "Contribution to the Gini coefficient") + pth() + leg_rows(1)
}
p_spec <- function() {               # the Gini coefficient by specification
  d <- copy(sv); d[, specification := factor(specification, levels = rev(specification))]
  ggplot(d, aes(specification, gini)) + geom_segment(aes(xend = specification, y = sv$gini[1], yend = gini), colour = "#cbd5e1", linewidth = 1.4) +
    geom_point(aes(colour = abs(gini_delta) > DEF$thr_gini), size = 2.2) + coord_flip() +
    scale_colour_manual(values = c(`FALSE` = NAVY, `TRUE` = RED), guide = "none") + geom_hline(yintercept = sv$gini[1], colour = RED, linetype = "22") +
    labs(x = NULL, y = "Gini coefficient") + pth()
}
p_unit_lorenz <- function() {        # Lorenz curves over admissions and over patients
  ggplot() + geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = GREY) +
    geom_line(data = as.data.table(A$lorenz_all), aes(pop, cost, colour = "Admissions"), linewidth = 1) +
    geom_line(data = pl2, aes(pop, cost, colour = "Patients"), linewidth = 1) +
    scale_colour_manual(values = c(Admissions = NAVY, Patients = RED), name = NULL) +
    scale_x_continuous(labels = percent_format(accuracy = 1), expand = c(0, 0)) + scale_y_continuous(labels = percent_format(accuracy = 1), expand = c(0, 0)) +
    labs(x = "Cumulative share of the unit", y = "Cumulative share of spending") + pth() + leg_rows(1)
}
fig_sources <- function() collage(lapply(list(p_gini_decomp(), p_spec()), fr),
  titles = c("Gini coefficient components by classification", "Gini coefficient by specification"),
  name = "fig-sources", wide = 1:2)
