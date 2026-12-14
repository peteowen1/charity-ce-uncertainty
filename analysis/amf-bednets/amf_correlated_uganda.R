# What happens to GiveWell's AMF uncertainty for Uganda when some inputs move together?
#
# Method: take GiveWell's own 5,000 Monte Carlo draws for each input (data-raw/givewell-amf/,
# saved 28 Oct 2026), keep every input's values exactly as GiveWell drew them, and only change
# which values are paired up in each run (Iman-Conover rank reordering). So any change in the
# result comes from the links between inputs, not from different input ranges.
#
# Step 1 checks that GiveWell's formula, applied to its own draws, reproduces its own results.
# Step 2 re-runs with links switched on, as scenarios. The link strengths are ASSUMPTIONS, not
# sourced estimates: they show how much the answer depends on them.
suppressPackageStartupMessages(library(readxl))
source("analysis/amf-bednets/R/givewell_runs.R")  # read_runs(), final_ce(), programmes()
set.seed(20261028)

mc_path <- "data-raw/givewell-amf/amf-monte-carlo-2026-10-28.xlsx"
funding_bar <- 6  # GiveWell's bar in multiples of its benchmark (May 2026)

sims <- read_runs(mc_path, "Uganda")
cat(sprintf("Uganda: %d GiveWell runs read\n", nrow(sims)))
stopifnot(nrow(sims) == 5000)

# ---- Step 1: does the formula reproduce GiveWell's own results? ----
mine <- final_ce(sims)
max_gap <- max(abs(mine - sims$gw_final))
cat(sprintf("Step 1: largest gap between my formula and GiveWell's final figure over 5,000 runs: %.2e\n", max_gap))
stopifnot(max_gap < 1e-6)

# ---- Step 2: re-pair the draws so chosen inputs move together ----
uncertain <- c("cost", "years", "mort", "effect", "adj_over5", "adj_dev", "adj_other", "adj_grantee", "adj_funging")
cat(sprintf("GiveWell's draws: largest correlation between any two inputs = %.3f\n",
            max(abs(cor(sims[uncertain], method = "spearman")[upper.tri(diag(9))]))))

# Iman-Conover: reorder each column so its ranks follow correlated normal scores
reorder_draws <- function(d, links) {
  k <- length(uncertain)
  R <- diag(k); dimnames(R) <- list(uncertain, uncertain)
  for (l in links) { R[l$a, l$b] <- l$rho; R[l$b, l$a] <- l$rho }
  z <- matrix(rnorm(nrow(d) * k), ncol = k) %*% chol(R)
  out <- d
  for (j in seq_len(k)) out[[uncertain[j]]] <- sort(d[[uncertain[j]]])[rank(z[, j], ties.method = "first")]
  out
}

summarise <- function(x, label) {
  q <- quantile(x, c(0.05, 0.25, 0.5, 0.75, 0.95))
  data.frame(scenario = label, mean = mean(x), p5 = q[[1]], p25 = q[[2]], median = q[[3]],
             p75 = q[[4]], p95 = q[[5]], below_bar = mean(x < funding_bar), below_cash = mean(x < 1))
}

# Links, per the 28 Oct 2026 walk-through with Pete:
#  - nets that wear out faster also protect less: years <-> effect, positive
#  - cheaper nets may be lower quality: cost per child <-> years, positive (narrows the range)
scenarios <- list(
  "GiveWell (no links)"                  = list(),
  "Years-effect 0.3"                     = list(list(a = "years", b = "effect", rho = 0.3)),
  "Years-effect 0.6"                     = list(list(a = "years", b = "effect", rho = 0.6)),
  "Cost-years 0.3"                       = list(list(a = "cost", b = "years", rho = 0.3)),
  "Years-effect 0.6 + cost-years 0.3"    = list(list(a = "years", b = "effect", rho = 0.6),
                                                list(a = "cost", b = "years", rho = 0.3))
)

n_rep <- 20  # repeat each reordering to average out the shuffle's own noise
res <- do.call(rbind, lapply(names(scenarios), function(nm) {
  if (length(scenarios[[nm]]) == 0) return(summarise(sims$gw_final, nm))
  reps <- do.call(rbind, lapply(seq_len(n_rep), function(i) summarise(final_ce(reorder_draws(sims, scenarios[[nm]])), nm)))
  cbind(scenario = nm, as.data.frame(lapply(reps[-1], mean)))
}))

# Noise floor: an Iman-Conover run with NO links should match GiveWell's row
noise <- do.call(rbind, lapply(seq_len(n_rep), function(i) summarise(final_ce(reorder_draws(sims, list())), "shuffle")))
cat(sprintf("Noise floor (reshuffled, no links, %d repeats): share below bar %.3f to %.3f\n",
            n_rep, min(noise$below_bar), max(noise$below_bar)))

# ---- Step 3: what drives the spread, and does the death rate's shape matter? ----
# log(final) is a sum of log terms, so each input's share of its variance is a clean breakdown
logs <- data.frame(cost = -log(sims$cost), years = log(sims$years), mort = log(pmax(sims$mort, 1e-12)),
                   effect = log(pmax(sims$effect, 1e-12)), adj_over5 = log1p(sims$adj_over5),
                   adj_dev = log1p(sims$adj_dev), adj_other = log1p(sims$adj_other),
                   adj_grantee = log1p(sims$adj_grantee), adj_funging = log1p(sims$adj_funging + sims$adj_leverage))
shares <- sort(sapply(logs, var) / sum(sapply(logs, var)), decreasing = TRUE)
cat("Share of the spread in log(cost-effectiveness), by input:\n"); print(round(shares, 3))

# GiveWell draws the under-5 malaria death rate from a normal curve cut off at zero (25th 0.32%,
# mean 0.64%, 75th 0.89% a year), so ~5% of runs have a rate under 0.1%. A death rate is more
# usually modelled as lognormal (never zero, skewed up). Same 25th and 75th percentiles:
p25 <- 0.0032; p75 <- 0.0089
mu <- (log(p25) + log(p75)) / 2; sigma <- (log(p75) - log(p25)) / (2 * qnorm(0.75))
alt <- sims
alt$mort <- sort(qlnorm(ppoints(nrow(sims)), mu, sigma))[rank(sims$mort, ties.method = "first")]
cat(sprintf("Death rate, GiveWell's draws: mean %.4f, runs under 0.1%%: %.1f%%\n", mean(sims$mort), 100 * mean(sims$mort < 0.001)))
cat(sprintf("Death rate, lognormal (same 25th/75th): mean %.4f, runs under 0.1%%: %.1f%%\n", mean(alt$mort), 100 * mean(alt$mort < 0.001)))
res <- rbind(res, summarise(final_ce(alt), "Death rate lognormal (same 25th/75th)"))

# That version also raises the average death rate, so it mixes two changes. GiveWell's own engine
# fits a lognormal to the mean and 25th percentile; do the same so the average is unchanged.
m <- 0.00644200767805106  # GiveWell's mean ('Inputs Uganda' C6)
sigma2 <- -qnorm(0.75) + sqrt(qnorm(0.75)^2 + 2 * log(m / p25))
mu2 <- log(m) - sigma2^2 / 2
alt2 <- sims
alt2$mort <- sort(qlnorm(ppoints(nrow(sims)), mu2, sigma2))[rank(sims$mort, ties.method = "first")]
cat(sprintf("Death rate, lognormal (same mean and 25th): mean %.4f, 75th %.4f, runs under 0.1%%: %.1f%%\n",
            mean(alt2$mort), quantile(alt2$mort, 0.75), 100 * mean(alt2$mort < 0.001)))
res <- rbind(res, summarise(final_ce(alt2), "Death rate lognormal (same mean and 25th)"))

# ---- Step 4: what if WHO's malaria death count is right instead of GBD's? ----
# GBD 2019 (GiveWell's 'GBD estimates' tab): Uganda malaria deaths, all ages, 22,587 (95% 7,949-43,010).
# WHO World Malaria Report 2025, annex 4H (data-raw/who-wmr/): Uganda 2019, 15,947 (14,200-18,300).
# WHO publishes no under-5 split in that annex, so this assumes the all-ages ratio holds for under-5s.
who_ratio <- 15947 / 22587
who <- sims; who$mort <- sims$mort * who_ratio
cat(sprintf("WHO/GBD ratio for Uganda malaria deaths, 2019, all ages: %.3f\n", who_ratio))
res <- rbind(res, summarise(final_ce(who), "Death rate scaled to WHO's count (x0.71)"))

print(res, digits = 3, row.names = FALSE)

fmt <- function(x) sprintf("%.1f", x)
pct <- function(x) sprintf("%.0f%%", 100 * x)
lines <- c(
  "# AMF Uganda: GiveWell's uncertainty with and without linked inputs",
  "",
  "Cost-effectiveness in multiples of GiveWell's benchmark (higher is better). 'Below 6x bar' = share of",
  "runs under GiveWell's funding bar (lower is better). Link strengths are assumptions, not sourced.",
  "",
  "| Scenario | Mean | Median | 5th pct | 25th | 75th | 95th pct | Below 6x bar | Below 1x (cash) |",
  "|---|---|---|---|---|---|---|---|---|",
  sprintf("| %s | %s | %s | %s | %s | %s | %s | %s | %s |", res$scenario, fmt(res$mean), fmt(res$median),
          fmt(res$p5), fmt(res$p25), fmt(res$p75), fmt(res$p95), pct(res$below_bar), pct(res$below_cash))
)
writeLines(lines, "analysis/amf-bednets/output/uganda-correlated.md")
