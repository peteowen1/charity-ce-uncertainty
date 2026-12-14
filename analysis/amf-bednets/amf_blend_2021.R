# AMF re-scored with GiveWell's OWN seasonal-malaria (SMC) method for death rates.
#
# GiveWell's SMC model blends GBD 2021 with UN IGME at roughly equal weight (0.35-0.5 each, rest on
# surveys/MAP). Its AMF model uses GBD 2019 alone. Here, for each AMF country:
#   step 1 "year update":  GBD 2021 edition, 2021 rate        (from the SMC sheet's GBD tab)
#   step 2 "SMC blend":    50% GBD 2021 + 50% UN IGME 2021     (current UN edition, UNICEF SDMX)
# Each is an annual malaria death rate among 1-59-month-olds; GiveWell's 5,000 AMF death-rate draws are
# scaled by (new rate / AMF's GBD 2019 rate) and its formula re-run.
suppressPackageStartupMessages(library(readxl))
source("analysis/amf-bednets/R/givewell_runs.R")  # read_runs(), final_ce(), programmes()

mc_path <- "data-raw/givewell-amf/amf-monte-carlo-2026-10-28.xlsx"
amf_path <- "data-raw/givewell-amf/amf-cea-2026-10-28.xlsx"
smc_path <- "data-raw/givewell-smc/smc-cea-2026-10-28.xlsx"
un_path <- "data-raw/un-igme/cme_cause_of_death_2021.csv"
funding_bar <- 6
iso <- c(Chad = "TCD", DRC = "COD", Guinea = "GIN", Nigeria = "NGA", `South Sudan` = "SSD", Togo = "TGO", Uganda = "UGA")
code <- function(x) sub(":.*$", "", x)

# ---- GBD 2021 edition: deaths and population, under 5 and under 28 days, 2021 ----
g <- as.data.frame(lapply(read_excel(smc_path, sheet = "GBD estimates", col_names = FALSE, .name_repair = "minimal"), as.character))
g <- g[-(1:2), ]
alias <- c("Democratic Republic of the Congo" = "DRC")
fix <- function(x) ifelse(x %in% names(alias), alias[x], x)
find_deaths <- function(age) {
  out <- c()
  for (j in seq_len(ncol(g) - 8)) {
    b <- g[, j:(j + 8)]
    hit <- which(b[[1]] == "Deaths" & b[[4]] == age & b[[5]] == "Malaria" & b[[6]] == "Number" & suppressWarnings(as.numeric(b[[7]])) == 2021)
    if (length(hit)) out <- c(out, setNames(as.numeric(b[hit, 8]), fix(b[hit, 2])))
  }
  out[!duplicated(names(out))]
}
pop_of <- function(age) {  # locate the population block by content: readxl may drop a blank first column
  k <- which(sapply(g, function(col) any(col == "Population", na.rm = TRUE)))[1]  # 'Population' measure column
  hit <- which(g[[k]] == "Population" & g[[k - 2]] == age & suppressWarnings(as.numeric(g[[k - 1]])) == 2021 & g[[k - 3]] == "both")
  v <- setNames(as.numeric(g[hit, k + 2]), fix(g[hit, k - 4])); v[!duplicated(names(v))] }
d5 <- find_deaths("<5 years"); d28 <- find_deaths("<28 days"); p5 <- pop_of("<5 years"); p28 <- pop_of("<28 days")
gbd21 <- sapply(names(iso), function(c) (d5[[c]] - d28[[c]]) / (p5[[c]] - p28[[c]]))

# ---- UN IGME current edition, 2021: probability of dying of malaria 1-59 months -> annual rate ----
un <- read.csv(un_path, check.names = FALSE); names(un) <- sub(":.*$", "", names(un))
un <- un[code(un$INDICATOR) == "RATE" & code(un$CAUSE_OF_DEATH) == "MALARIA" & code(un$SEX) == "_T" &
           code(un$AGE_GROUP) == "M1T59" & code(un$REF_AREA) %in% iso, ]
un21 <- setNames(un$OBS_VALUE / 1000 / (59 / 12), names(iso)[match(code(un$REF_AREA), iso)])[names(iso)]

# ---- AMF's own input: GBD 2019, 1-59 months (Main CEA tab, column order below) ----
main <- read_excel(amf_path, sheet = "Main CEA", col_names = FALSE, .name_repair = "minimal")
first <- sapply(seq_len(nrow(main)), function(i) { v <- unlist(main[i, ]); v <- v[!is.na(v)]; if (length(v)) as.character(v[1]) else "" })
vals <- suppressWarnings(as.numeric(unlist(main[which(grepl("^Annual malaria mortality rate among 1-59-month-olds", first)), ])))
gbd19 <- setNames(vals[!is.na(vals)], c("Chad", "DRC", "Guinea", "Nigeria, GF states", "Nigeria, PMI states", "South Sudan", "Togo", "Uganda"))
stopifnot(length(gbd19) == 8, length(gbd21) == 7, all(!is.na(un21)))
cat("Anchor: GBD 2021 rates in plausible range:", all(gbd21 > 0.0005 & gbd21 < 0.01), "\n")

# ---- Re-score GiveWell's runs ----
out <- do.call(rbind, lapply(programmes(mc_path), function(p) {
  s <- read_runs(mc_path, p); stopifnot(nrow(s) == 5000, max(abs(final_ce(s) - s$gw_final)) < 1e-6)
  c_ <- sub(",.*$", "", p)
  blend <- 0.5 * gbd21[[c_]] + 0.5 * un21[[c_]]
  # Nigeria: AMF uses state-level GBD 2019 rates; apply the national change in proportion
  base <- if (c_ == "Nigeria") gbd19[[p]] else gbd19[[p]]
  nat19 <- if (c_ == "Nigeria") mean(gbd19[c("Nigeria, GF states", "Nigeria, PMI states")]) else gbd19[[p]]
  r_year <- gbd21[[c_]] / nat19; r_blend <- blend / nat19
  x_y <- s; x_y$mort <- s$mort * r_year; x_b <- s; x_b$mort <- s$mort * r_blend
  fy <- final_ce(x_y); fb <- final_ce(x_b)
  data.frame(programme = p, gbd19 = 100 * gbd19[[p]], gbd21 = 100 * gbd21[[c_]], un21 = 100 * un21[[c_]], blend = 100 * blend,
             gw = mean(s$gw_final), year_update = mean(fy), smc_blend = mean(fb),
             gw_below = mean(s$gw_final < funding_bar), blend_below = mean(fb < funding_bar),
             b_p5 = quantile(fb, .05), b_p25 = quantile(fb, .25), b_p75 = quantile(fb, .75), b_p95 = quantile(fb, .95),
             g_p5 = quantile(s$gw_final, .05), g_p25 = quantile(s$gw_final, .25), g_p75 = quantile(s$gw_final, .75), g_p95 = quantile(s$gw_final, .95))
}))
out$gw_rank <- rank(-out$gw); out$blend_rank <- rank(-out$smc_blend)
out <- out[order(-out$gw), ]; rownames(out) <- NULL
print(out[, c("programme", "gbd19", "gbd21", "un21", "blend", "gw", "year_update", "smc_blend", "gw_below", "blend_below", "gw_rank", "blend_rank")], digits = 3)
write.csv(out, "analysis/amf-bednets/output/smc-blend-2021.csv", row.names = FALSE)

writeLines(c(
  "# AMF re-scored with GiveWell's own SMC death-rate method (50% GBD 2021 + 50% UN IGME 2021)",
  "",
  "Death rates: annual malaria deaths per 100 children aged 1-59 months. Cost-effectiveness: mean of GiveWell's",
  "5,000 runs, multiples of its benchmark (higher is better; bar 6x). 'Below 6x' = share of runs under the bar (lower is better).",
  "",
  "| Programme | AMF input (GBD 2019) | GBD 2021 | UN 2021 | Blend | GiveWell | GBD 2021 only | SMC-style blend | Rank | Below 6x |",
  "|---|---|---|---|---|---|---|---|---|---|",
  sprintf("| %s | %.3f%% | %.3f%% | %.3f%% | %.3f%% | %.1f | %.1f | %.1f | %d → %d | %.0f%% → %.0f%% |", out$programme, out$gbd19,
          out$gbd21, out$un21, out$blend, out$gw, out$year_update, out$smc_blend, as.integer(out$gw_rank), as.integer(out$blend_rank),
          100 * out$gw_below, 100 * out$blend_below)), "analysis/amf-bednets/output/smc-blend-2021.md")
