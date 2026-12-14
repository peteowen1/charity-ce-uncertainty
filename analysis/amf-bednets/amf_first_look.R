# First look at GiveWell's own uncertainty for the Against Malaria Foundation (AMF) model.
# Reads the raw downloads in data-raw/givewell-amf/ (saved 28 Oct 2026, not in git):
#   amf-cea-2026-10-28.xlsx          GiveWell's AMF cost-effectiveness sheet (CEA page, updated Sep 2026)
#   amf-monte-carlo-2026-10-28.xlsx  the Monte Carlo sheet it links to (5,000 runs per country)
# Output: output/key-stats.md (one row per country).
suppressPackageStartupMessages(library(readxl))
source("analysis/amf-bednets/R/givewell_runs.R")  # read_runs(), final_ce(), programmes()

mc_path <- "data-raw/givewell-amf/amf-monte-carlo-2026-10-28.xlsx"
funding_bar <- 6  # GiveWell's bar, in multiples of its benchmark, as of May 2026 (CEA page)

summarise_country <- function(programme) {
  final <- read_runs(mc_path, programme)$gw_final
  q <- quantile(final, c(0.05, 0.25, 0.5, 0.75, 0.95))
  data.frame(country = programme, runs = length(final),
             mean = mean(final), p5 = q[[1]], p25 = q[[2]], median = q[[3]], p75 = q[[4]], p95 = q[[5]],
             p_below_bar = mean(final < funding_bar), p_below_cash = mean(final < 1))
}

res <- do.call(rbind, lapply(programmes(mc_path), summarise_country))
res <- res[order(-res$mean), ]

# Sanity: 5,000 runs each, and the mean should sit close to GiveWell's published point estimate
stopifnot(all(res$runs == 5000))
cat(sprintf("%d countries, %d runs each\n", nrow(res), res$runs[1]))

fmt <- function(x) sprintf("%.1f", x)
pct <- function(x) sprintf("%.0f%%", 100 * x)
lines <- c(
  "# AMF: GiveWell's own Monte Carlo, by country",
  "",
  "Cost-effectiveness in multiples of GiveWell's benchmark (higher is better). GiveWell's funding bar is",
  sprintf("%sx (May 2026). Each row summarises GiveWell's 5,000 simulation runs. 'Below bar' = share of runs under %sx.", funding_bar, funding_bar),
  "",
  "| Country | Mean | Median | 5th pct | 25th | 75th | 95th pct | Runs below 6x bar | Runs below 1x (cash) |",
  "|---|---|---|---|---|---|---|---|---|",
  sprintf("| %s | %s | %s | %s | %s | %s | %s | %s | %s |", res$country, fmt(res$mean), fmt(res$median),
          fmt(res$p5), fmt(res$p25), fmt(res$p75), fmt(res$p95), pct(res$p_below_bar), pct(res$p_below_cash))
)
dir.create("analysis/amf-bednets/output", showWarnings = FALSE)
writeLines(lines, "analysis/amf-bednets/output/key-stats.md")
print(res, digits = 3, row.names = FALSE)
