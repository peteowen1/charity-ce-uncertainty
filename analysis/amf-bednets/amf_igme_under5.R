# AMF by country: GiveWell's results with three different malaria death counts.
#
# GiveWell's under-5 death rates come from GBD 2019. Two alternatives:
#   - WHO World Malaria Report 2025 (annex 4H): all-ages deaths only (see amf_who_vs_gbd.R)
#   - UN IGME / WHO "CA CODE" cause-of-death estimates: UNDER-5 malaria deaths, which is the age group
#     GiveWell's death-rate input is about. WHO's own under-5 malaria figures come from this source.
#     Downloaded 28 Oct 2026 from UNICEF's SDMX service (dataflow CME_CAUSE_OF_DEATH, used by
#     childmortality.org) into data-raw/un-igme/cme_cause_of_death_2019.csv.
# For each, scale GiveWell's own 5,000 death-rate draws by (alternative / GBD, 2019) and re-run its
# formula. Nigeria's two programmes share the national ratio.
suppressPackageStartupMessages(library(readxl))
source("analysis/amf-bednets/R/givewell_runs.R")  # read_runs(), final_ce(), programmes()

cea_path <- "data-raw/givewell-amf/amf-cea-2026-10-28.xlsx"
mc_path <- "data-raw/givewell-amf/amf-monte-carlo-2026-10-28.xlsx"
who_path <- "data-raw/who-wmr/wmr2025_annex_4h.xlsx"
igme_path <- "data-raw/un-igme/cme_cause_of_death_2019.csv"
funding_bar <- 6
iso <- c(Chad = "TCD", DRC = "COD", Guinea = "GIN", Nigeria = "NGA", `South Sudan` = "SSD", Togo = "TGO", Uganda = "UGA")

# ---- GBD 2019 malaria deaths by age (blocks side by side in the tab; columns val, upper, lower) ----
gbd_raw <- as.data.frame(lapply(read_excel(cea_path, sheet = "GBD estimates", col_names = FALSE,
                                           .name_repair = "minimal"), as.character))
gbd_deaths <- function(age) {
  for (j in seq_len(ncol(gbd_raw) - 9)) {
    b <- gbd_raw[, j:(j + 9)]
    hit <- which(b[[1]] == "Deaths" & b[[4]] == age & b[[5]] == "Malaria" & b[[6]] == "Number" &
                   suppressWarnings(as.numeric(b[[7]])) == 2019 & b[[2]] %in% names(iso))
    if (length(hit)) return(setNames(as.numeric(b[hit, 8]), b[hit, 2]))
  }
  stop("GBD block not found for ", age)
}
gbd_all <- gbd_deaths("All ages")
gbd_u5 <- gbd_deaths("<5 years")

# ---- WHO WMR 2025, all ages, 2019 ----
who <- read_excel(who_path, sheet = "Long_Format")
who <- who[who$year == 2019 & who$indicator == "Deaths Point" & who$iso %in% iso, ]
who_all <- setNames(as.numeric(who$value), names(iso)[match(who$iso, iso)])

# ---- UN IGME / CA CODE, under 5, 2019 ----
igme <- read.csv(igme_path, check.names = FALSE)
names(igme) <- sub(":.*$", "", names(igme))
code <- function(x) sub(":.*$", "", x)
igme <- igme[code(igme$INDICATOR) == "DEATHS" & code(igme$CAUSE_OF_DEATH) == "MALARIA" & code(igme$SEX) == "_T" &
               code(igme$AGE_GROUP) == "Y0T4" & code(igme$REF_AREA) %in% iso, ]
igme_u5 <- setNames(igme$OBS_VALUE, names(iso)[match(code(igme$REF_AREA), iso)])
igme_lo <- setNames(igme$LOWER_BOUND, names(igme_u5)); igme_hi <- setNames(igme$UPPER_BOUND, names(igme_u5))
stopifnot(length(gbd_all) == 7, length(gbd_u5) == 7, length(who_all) == 7, length(igme_u5) == 7)

# ---- Like-for-like RATES (preferred): annual malaria death rate among children aged 1-59 months ----
# GiveWell's input: 'Annual malaria mortality rate among 1-59-month-olds (2019)', from GBD (Main CEA tab).
# UN IGME publishes the probability of dying of malaria between 1 and 59 months, per 1,000 children
# aged 1 month. Annual rate ~= probability / (59/12 years). This ignores children who die of other
# causes first, which understates the UN's annual rate by a few percent in high-mortality countries.
igme_all <- read.csv(igme_path, check.names = FALSE); names(igme_all) <- sub(":.*$", "", names(igme_all))
igme_q <- igme_all[code(igme_all$INDICATOR) == "RATE" & code(igme_all$CAUSE_OF_DEATH) == "MALARIA" &
                     code(igme_all$SEX) == "_T" & code(igme_all$AGE_GROUP) == "M1T59" & code(igme_all$REF_AREA) %in% iso, ]
un_rate <- setNames(igme_q$OBS_VALUE / 1000 / (59 / 12), names(iso)[match(code(igme_q$REF_AREA), iso)])

main <- read_excel(cea_path, sheet = "Main CEA", col_names = FALSE, .name_repair = "minimal")
row <- which(grepl("^Annual malaria mortality rate among 1-59-month-olds", trimws(sapply(seq_len(nrow(main)), function(i) {
  v <- unlist(main[i, ]); v <- v[!is.na(v)]; if (length(v)) as.character(v[1]) else "" }))))
stopifnot(length(row) == 1)
vals <- suppressWarnings(as.numeric(unlist(main[row, ]))); vals <- vals[!is.na(vals)]
# Column order in the Main CEA tab
gw_rate <- setNames(vals, c("Chad", "DRC", "Guinea", "Nigeria, GF states", "Nigeria, PMI states", "South Sudan", "Togo", "Uganda"))
stopifnot(length(vals) == 8, all(vals > 0.001 & vals < 0.01))

# ---- GiveWell's runs and formula ----
scaled <- function(s, ratio) { s$mort <- s$mort * ratio; final_ce(s) }

out <- do.call(rbind, lapply(programmes(mc_path), function(p) {
  s <- read_runs(mc_path, p)
  stopifnot(nrow(s) == 5000, max(abs(final_ce(s) - s$gw_final)) < 1e-6)
  c_ <- sub(",.*$", "", p)
  r_who <- who_all[[c_]] / gbd_all[[c_]]; r_count <- igme_u5[[c_]] / gbd_u5[[c_]]
  r_un <- un_rate[[c_]] / gw_rate[[p]]  # rates, same age band: the preferred comparison
  x_who <- scaled(s, r_who); x_un <- scaled(s, r_un)
  data.frame(programme = p, gw_rate = 100 * gw_rate[[p]], un_rate = 100 * un_rate[[c_]],
             ratio_un = r_un, ratio_count = r_count, ratio_who = r_who,
             gw = mean(s$gw_final), who = mean(x_who), un = mean(x_un),
             gw_below = mean(s$gw_final < funding_bar), un_below = mean(x_un < funding_bar),
             setNames(as.list(quantile(s$gw_final, c(.05, .25, .75, .95))), c("gw_p5", "gw_p25", "gw_p75", "gw_p95")),
             setNames(as.list(quantile(x_un, c(.05, .25, .75, .95))), c("un_p5", "un_p25", "un_p75", "un_p95")))
}))
out$gw_rank <- rank(-out$gw); out$un_rank <- rank(-out$un)
out <- out[order(-out$gw), ]
print(out[, 1:13], digits = 3, row.names = FALSE)
write.csv(out, "analysis/amf-bednets/output/three-death-counts.csv", row.names = FALSE)  # feeds amf_charts.R

fmt <- function(x) format(round(x), big.mark = ",")
writeLines(c(
  "# AMF: GiveWell's results with three malaria death counts",
  "",
  "Death rate = annual malaria deaths per 100 children aged 1-59 months, 2019 (GiveWell's input is GBD's;",
  "UN = UN IGME / WHO CA CODE, converted from a 1-59-month probability). Cost-effectiveness = mean of",
  "GiveWell's 5,000 runs, in multiples of its benchmark (higher is better; funding bar 6x). 'Below 6x' =",
  "share of runs under the bar (lower is better). 'Count ratio' and 'WHO all-ages' are earlier, cruder versions.",
  "",
  "| Programme | Death rate: GBD | UN | UN ÷ GBD (rate) | Count ratio | GiveWell (GBD) | With WHO all-ages | With UN rate | Rank GW → UN | Below 6x: GW → UN |",
  "|---|---|---|---|---|---|---|---|---|---|",
  sprintf("| %s | %.3f%% | %.3f%% | %.2f | %.2f | %.1f | %.1f | %.1f | %d → %d | %.0f%% → %.0f%% |", out$programme,
          out$gw_rate, out$un_rate, out$ratio_un, out$ratio_count, out$gw, out$who, out$un, as.integer(out$gw_rank),
          as.integer(out$un_rank), 100 * out$gw_below, 100 * out$un_below)
), "analysis/amf-bednets/output/three-death-counts.md")
