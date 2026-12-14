# Does the answer for each AMF country change if WHO's malaria death count is right instead of GBD's?
#
# GiveWell's death rates come from GBD 2019 (its AMF sheet, tab 'GBD estimates'). WHO's World Malaria
# Report 2025 (annex 4H, built with Malaria Atlas Project methods) gives its own count with a range.
# For each country: ratio = WHO deaths / GBD deaths (2019, all ages), then scale GiveWell's own 5,000
# death-rate draws by that ratio and re-run its formula. Assumes the all-ages ratio holds for under-5s
# (WHO's annex has no under-5 split). Nigeria's two programmes share the national ratio.
suppressPackageStartupMessages(library(readxl))
source("analysis/amf-bednets/R/givewell_runs.R")  # read_runs(), final_ce(), programmes()

cea_path <- "data-raw/givewell-amf/amf-cea-2026-10-28.xlsx"
mc_path <- "data-raw/givewell-amf/amf-monte-carlo-2026-10-28.xlsx"
who_path <- "data-raw/who-wmr/wmr2025_annex_4h.xlsx"
funding_bar <- 6

# ---- GBD 2019 malaria deaths, all ages (blocks sit side by side in the tab; columns val, upper, lower) ----
gbd_raw <- read_excel(cea_path, sheet = "GBD estimates", col_names = FALSE, .name_repair = "minimal")
gbd_raw <- as.data.frame(lapply(gbd_raw, as.character))
gbd <- NULL
for (j in seq_len(ncol(gbd_raw) - 9)) {
  b <- gbd_raw[, j:(j + 9)]
  hit <- which(b[[1]] == "Deaths" & b[[4]] == "All ages" & b[[5]] == "Malaria" & b[[6]] == "Number" &
                 suppressWarnings(as.numeric(b[[7]])) == 2019)
  if (length(hit)) gbd <- rbind(gbd, data.frame(country = b[hit, 2], gbd = as.numeric(b[hit, 8]),
                                                 gbd_upper = as.numeric(b[hit, 9]), gbd_lower = as.numeric(b[hit, 10])))
}

# ---- WHO WMR 2025, 2019 deaths ----
who_long <- read_excel(who_path, sheet = "Long_Format")
who_long <- who_long[who_long$year == 2019 & grepl("^Deaths", who_long$indicator), ]
who_wide <- reshape(as.data.frame(who_long[, c("country", "indicator", "value")]), idvar = "country",
                    timevar = "indicator", direction = "wide")
names(who_wide) <- c("country", "who_lower", "who", "who_upper")
who_wide[-1] <- lapply(who_wide[-1], function(x) suppressWarnings(as.numeric(x)))  # "–" = no estimate
who_wide$country[who_wide$country == "Democratic Republic of the Congo"] <- "DRC"

# ---- GiveWell's simulation runs ----
out <- do.call(rbind, lapply(programmes(mc_path), function(p) {
  s <- read_runs(mc_path, p)
  stopifnot(nrow(s) == 5000, max(abs(final_ce(s) - s$gw_final)) < 1e-6)  # formula reproduces GiveWell
  ctry <- sub(",.*$", "", p)
  g <- gbd[gbd$country == ctry, ]; w <- who_wide[who_wide$country == ctry, ]
  stopifnot(nrow(g) == 1, nrow(w) == 1)
  ratio <- w$who / g$gbd
  s_who <- s; s_who$mort <- s$mort * ratio
  data.frame(programme = p, gbd_deaths = g$gbd, who_deaths = w$who, who_range = sprintf("%s-%s", w$who_lower, w$who_upper),
             ratio = ratio, gw_mean = mean(s$gw_final), who_mean = mean(final_ce(s_who)),
             gw_below = mean(s$gw_final < funding_bar), who_below = mean(final_ce(s_who) < funding_bar))
}))
out$gw_rank <- rank(-out$gw_mean); out$who_rank <- rank(-out$who_mean)
out <- out[order(-out$gw_mean), ]
cat(sprintf("%d programmes; GBD rows found %d, WHO rows found %d\n", nrow(out), nrow(gbd), nrow(who_wide)))
print(out, digits = 3, row.names = FALSE)

fmt <- function(x) format(round(x), big.mark = ",")
lines <- c(
  "# AMF: GiveWell's results if WHO's malaria death counts replace GBD's",
  "",
  "Deaths: malaria deaths in 2019, all ages. Cost-effectiveness in multiples of GiveWell's benchmark",
  "(higher is better); 'below 6x' = share of GiveWell's 5,000 runs under its funding bar (lower is better).",
  "Assumes WHO's all-ages ratio to GBD holds for under-5s.",
  "",
  "| Programme | GBD deaths | WHO deaths (range) | WHO ÷ GBD | GiveWell mean | Mean with WHO | Rank GW → WHO | Below 6x: GW → WHO |",
  "|---|---|---|---|---|---|---|---|",
  sprintf("| %s | %s | %s (%s) | %.2f | %.1f | %.1f | %d → %d | %.0f%% → %.0f%% |", out$programme, fmt(out$gbd_deaths),
          fmt(out$who_deaths), out$who_range, out$ratio, out$gw_mean, out$who_mean, as.integer(out$gw_rank),
          as.integer(out$who_rank), 100 * out$gw_below, 100 * out$who_below)
)
writeLines(lines, "analysis/amf-bednets/output/who-vs-gbd.md")
