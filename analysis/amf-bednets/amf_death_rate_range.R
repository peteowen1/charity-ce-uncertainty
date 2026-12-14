# Why is GiveWell's range for the child malaria death rate so wide?
#
# Context: in GiveWell's AMF model the under-5 malaria death rate drives ~70% of the uncertainty
# in Uganda's result (amf_correlated_uganda.R, step 3). GiveWell's 25th-75th percentile range for it
# is about twice as wide as the Global Burden of Disease (GBD) study's own uncertainty would suggest.
# This script asks: if you take each ingredient of GiveWell's death rate, give each one the
# uncertainty its SOURCE states, and multiply them through GiveWell's own formula, how wide is the
# range? If it comes out close to GiveWell's, the width is explained. If narrower, the extra width is
# GiveWell staff judgement on top.
#
# What GiveWell says about its ranges (checked 9 Nov 2026):
#   - Cell note on 'Confidence intervals'!A6 of the AMF sheet: "These intervals are based on GiveWell
#     staff members' subjective levels of uncertainty for each parameter."
#   - Footnote 25 of https://www.givewell.org/international/technical/programs/insecticide-treated-nets :
#     three staff each gave a 50% range; a fourth reviewed them and "decided upon a final interval for
#     each parameter, using their subjective judgment." The 25th/75th cells are typed numbers, not
#     formulas (checked: no formula in 'Confidence intervals'!F11:AC11 apart from the best guesses).
#
# Run from the repo root:  Rscript analysis/amf-bednets/amf_death_rate_range.R
# Inputs: GiveWell's AMF sheet as downloaded 28 Oct 2026 (data-raw/givewell-amf/, git-ignored).
# Output: analysis/amf-bednets/output/death-rate-range.md
suppressPackageStartupMessages(library(readxl))
set.seed(20261109)

cea_path <- "data-raw/givewell-amf/amf-cea-2026-10-28.xlsx"
out_path <- "analysis/amf-bednets/output/death-rate-range.md"
n_draws <- 100000

# Programme order used across the AMF sheet (columns of 'Counterfactual malaria' and 'Main CEA')
programmes <- c("Chad", "DRC", "Guinea", "Nigeria, GF states", "Nigeria, PMI states",
                "South Sudan", "Togo", "Uganda")

# ---- Helper: pull one labelled row for the 8 programmes from a tab ----
# The sheet keeps labels in column E and the 8 programme values in columns I:P.
read_tab <- function(sheet) {
  as.data.frame(read_excel(cea_path, sheet = sheet, col_names = FALSE, .name_repair = "minimal"))
}
row_values <- function(tab, label) {
  hit <- which(trimws(tab[[5]]) == label)
  if (length(hit) != 1) stop("expected exactly one row labelled: ", label, " (found ", length(hit), ")")
  v <- suppressWarnings(as.numeric(unlist(tab[hit, 9:16])))
  v[is.na(v)] <- 0                        # the sheet writes "-" where a step doesn't apply
  setNames(v, programmes)
}

cf <- read_tab("Counterfactual malaria")
main <- read_tab("Main CEA")

# ---- Step 1: GiveWell's own range for the death rate ('Confidence intervals' tab, row 11) ----
# Layout: each programme has three columns (25th, best guess, 75th), starting at column F.
ci <- read_tab("Confidence intervals")
ci_row <- which(trimws(ci[[5]]) == "Malaria-attributable mortality rate among people under age five")
stopifnot(length(ci_row) == 1)
ci_vals <- suppressWarnings(as.numeric(unlist(ci[ci_row, 6:29])))
gw <- data.frame(programme = programmes,
                 p25 = ci_vals[seq(1, 24, 3)], best = ci_vals[seq(2, 24, 3)], p75 = ci_vals[seq(3, 24, 3)])
cat("Step 1: GiveWell's own 25th / best / 75th, as multiples of the best guess\n")
print(transform(gw, p25_x = round(p25 / best, 2), p75_x = round(p75 / best, 2))[, c(1, 5, 6)])

# ---- Step 2: rebuild GiveWell's best guess from its three ingredients ----
# best guess = (GBD direct rate x (1 + indirect deaths per direct death) - deaths SMC already prevents)
#              x (1 + rise in malaria expected if no new nets were handed out)
direct   <- row_values(cf, "Annual malaria mortality rate among 1-59-month-olds (2019)")      # from GBD 2019
smc      <- row_values(cf, "Malaria-attributable mortality reduction as a result of seasonal malaria chemoprevention (SMC)")
rise     <- row_values(cf, "Expected increase in malaria incidence in the absence of an ITN distribution")
coverage <- row_values(cf, "Baseline proportion of 1-59-month-old children sleeping under nets")
net_eff  <- row_values(cf, "Expected reduction in malaria incidence among people under age 5 sleeping under nets")
indirect_row <- which(trimws(main[[5]]) == "Indirect malaria deaths per direct malaria death")
indirect <- as.numeric(main[indirect_row, 8])                 # one value for all programmes (column H)
stopifnot(length(indirect_row) == 1, abs(indirect - 0.75) < 1e-12)

# The "rise if no nets" is itself built from net coverage and the net effect: removing nets that
# cut malaria by (coverage x effect) means malaria goes back up by 1 / (1 - coverage x effect) - 1.
rise_rebuilt <- 1 / (1 - coverage * net_eff) - 1
cat(sprintf("\nStep 2a: largest gap rebuilding 'rise if no nets' from coverage x effect: %.1e\n",
            max(abs(rise_rebuilt - rise))))
stopifnot(max(abs(rise_rebuilt - rise)) < 1e-6)

best_rebuilt <- (direct * (1 + indirect) - smc) * (1 + rise)
cat(sprintf("Step 2b: largest gap rebuilding GiveWell's best-guess death rate: %.1e (relative)\n",
            max(abs(best_rebuilt / gw$best - 1))))
stopifnot(max(abs(best_rebuilt / gw$best - 1)) < 1e-6)

# ---- Step 3: the uncertainty each ingredient's SOURCE gives it ----
# (a) GBD's own 95% interval on under-5 malaria deaths, 2019, from GiveWell's 'GBD estimates' tab.
#     The tab holds several blocks side by side; columns in each block are measure, location, sex,
#     age, cause, metric, year, val, upper, lower. National figures: Nigeria's two programmes and Chad
#     use subnational rates in GiveWell's sheet, so the national relative interval is a stand-in there.
gbd_raw <- as.data.frame(lapply(read_excel(cea_path, sheet = "GBD estimates", col_names = FALSE,
                                           .name_repair = "minimal"), as.character))
gbd_u5 <- NULL
for (j in seq_len(ncol(gbd_raw) - 9)) {
  b <- gbd_raw[, j:(j + 9)]
  hit <- which(b[[1]] == "Deaths" & b[[4]] == "<5 years" & b[[5]] == "Malaria" & b[[6]] == "Number" &
                 suppressWarnings(as.numeric(b[[7]])) == 2019)
  if (length(hit)) {
    gbd_u5 <- data.frame(location = b[hit, 2], val = as.numeric(b[hit, 8]),
                         upper = as.numeric(b[hit, 9]), lower = as.numeric(b[hit, 10]))
    break
  }
}
stopifnot(!is.null(gbd_u5))
country_of <- c(Chad = "Chad", DRC = "DRC", Guinea = "Guinea",
                `Nigeria, GF states` = "Nigeria", `Nigeria, PMI states` = "Nigeria",
                `South Sudan` = "South Sudan", Togo = "Togo", Uganda = "Uganda")
gbd <- gbd_u5[match(country_of, gbd_u5$location), ]
if (anyNA(gbd$val)) stop("GBD rows missing for: ", paste(names(country_of)[is.na(gbd$val)], collapse = ", "),
                         ". Locations in tab: ", paste(unique(gbd_u5$location), collapse = ", "))
# Turn the 95% interval into a standard deviation, as a multiple of GBD's best estimate.
# A normal curve has 95% of its mass within 1.96 sd either side, so sd = width / (2 x 1.96).
gbd_sd <- (gbd$upper - gbd$lower) / (2 * 1.96) / gbd$val
cat("\nStep 3a: GBD 95% interval, as multiples of its best estimate\n")
print(data.frame(programme = programmes, lower_x = round(gbd$lower / gbd$val, 2),
                 upper_x = round(gbd$upper / gbd$val, 2)), row.names = FALSE)

# (b) Indirect deaths per direct death: GiveWell's cell note ('Inputs'!E136) says experts told them
#     "roughly 0.5-1 indirect malaria deaths for every direct malaria death"; 0.75 is the midpoint.
#     Drawn evenly between 0.5 and 1 (the widest fair reading of "roughly 0.5-1").
# (c) Net effect on malaria: GiveWell's OWN 25th/75th for "Effect of ITN distributions on deaths
#     related to malaria" (same number as the incidence effect used in step 2; row 12 of the
#     'Confidence intervals' tab). No other source gives this per country, so GiveWell's range is kept.
eff_row <- which(trimws(ci[[5]]) == "Effect of ITN distributions on deaths related to malaria")
eff_vals <- suppressWarnings(as.numeric(unlist(ci[eff_row, 6:29])))
eff_p25 <- eff_vals[seq(1, 24, 3)]; eff_p75 <- eff_vals[seq(3, 24, 3)]
stopifnot(max(abs(eff_vals[seq(2, 24, 3)] - net_eff)) < 1e-9)   # same number as in step 2
# A normal's 25th-75th span is 1.349 sd, so sd = (75th - 25th) / 1.349
eff_sd <- (eff_p75 - eff_p25) / 1.349
# SMC deaths prevented and baseline net coverage: no range given in the sheet; held fixed.

# ---- Step 4: push those source ranges through GiveWell's formula ----
res <- data.frame()
for (k in seq_along(programmes)) {
  gbd_factor <- pmax(rnorm(n_draws, 1, gbd_sd[k]), 0)          # cut off at zero, as GiveWell does
  ind <- runif(n_draws, 0.5, 1)
  eff <- pmin(pmax(rnorm(n_draws, net_eff[k], eff_sd[k]), 0), 0.95)
  rate <- (direct[k] * gbd_factor * (1 + ind) - smc[k]) / (1 - coverage[k] * eff)
  q <- quantile(rate, c(0.25, 0.75)) / gw$best[k]
  res <- rbind(res, data.frame(
    programme = programmes[k],
    gw_25 = gw$p25[k] / gw$best[k], gw_75 = gw$p75[k] / gw$best[k],
    src_25 = q[[1]], src_75 = q[[2]],
    width_ratio = (gw$p75[k] - gw$p25[k]) / (gw$best[k] * (q[[2]] - q[[1]]))))
}
cat("\nStep 4: 25th-75th range of the death rate, as multiples of GiveWell's best guess\n")
print(transform(res, gw_25 = round(gw_25, 2), gw_75 = round(gw_75, 2), src_25 = round(src_25, 2),
                src_75 = round(src_75, 2), width_ratio = round(width_ratio, 1)), row.names = FALSE)

# ---- Write the table ----
fmt <- function(x) formatC(x, format = "f", digits = 2)
lines <- c(
  "# Child malaria death rate: GiveWell's range vs the range its sources support",
  "",
  "Under-5 malaria death rate, 25th to 75th percentile, as multiples of GiveWell's best guess",
  "(1.00 = best guess). 'Sources' pushes each ingredient's own stated uncertainty through GiveWell's",
  "formula: GBD 2019's 95% interval, 0.5-1 indirect deaths per direct death (GiveWell's experts), and",
  "GiveWell's own range for the net effect. 'Width ratio' = GiveWell's 25th-75th span divided by the",
  "sources' span; 1.0 means the sources explain the whole width, higher means extra staff judgement.",
  sprintf("%s draws per programme. Script: analysis/amf-bednets/amf_death_rate_range.R. Sheet as of 28 Oct 2026.",
          format(n_draws, big.mark = ",")),
  "",
  "| Programme | GiveWell 25th | GiveWell 75th | Sources 25th | Sources 75th | Width ratio |",
  "|---|---|---|---|---|---|",
  sprintf("| %s | %s | %s | %s | %s | %.1f |", res$programme, fmt(res$gw_25), fmt(res$gw_75),
          fmt(res$src_25), fmt(res$src_75), res$width_ratio))
writeLines(lines, out_path)
cat("\nWrote", out_path, "\n")
