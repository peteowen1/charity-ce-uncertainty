# Pure functions for GiveWell's AMF Monte Carlo sheet (saved 28 Oct 2026, data-raw/givewell-amf/).
# Kept free of side effects so they can be reused cleanly across analysis and test scripts.
# amf_first_look.R, amf_correlated_uganda.R, amf_igme_under5.R, amf_blend_2021.R and
# amf_who_vs_gbd.R source this file (switched 11 Nov 2026; their outputs were byte-identical before and after).

run_cols <- c("sim", "grant", "cost", "years", "mort", "effect", "adj_over5", "adj_dev", "adj_other",
              "adj_grantee", "adj_leverage", "adj_funging", "moral", "benchmark", "gw_people",
              "gw_deaths", "gw_initial", "gw_final")

# Programme names, from the "Results <programme>" tabs (8 as of 28 Oct 2026)
programmes <- function(mc_path) {
  sub("^Results ", "", grep("^Results ", readxl::excel_sheets(mc_path), value = TRUE))
}

# GiveWell's simulation runs for one programme: one row per run, inputs then GiveWell's own outputs
read_runs <- function(mc_path, programme) {
  raw <- readxl::read_excel(mc_path, sheet = paste("Results", programme), col_names = FALSE,
                            .name_repair = "minimal")
  h <- which(raw[[1]] == "Sim #")
  stopifnot(length(h) == 1, ncol(raw) == length(run_cols))
  s <- as.data.frame(lapply(raw[(h + 1):nrow(raw), ], function(x) suppressWarnings(as.numeric(x))))
  names(s) <- run_cols
  s[!is.na(s$sim), ]
}

# GiveWell's own summary block at the top of the same tab (Mean, Median, 5th/25th/75th/95th Pctl)
# for the "Final cost-effectiveness" column
read_summary <- function(mc_path, programme) {
  raw <- readxl::read_excel(mc_path, sheet = paste("Results", programme), col_names = FALSE,
                            .name_repair = "minimal", n_max = 11)
  stopifnot(raw[[1]][1] == "Statistic", raw[[2]][1] == "Final cost-effectiveness")
  stats <- raw[[1]][-1]; vals <- suppressWarnings(as.numeric(raw[[2]][-1]))
  setNames(vals[!is.na(stats)], stats[!is.na(stats)])
}

# GiveWell's formula, from the "Inputs <programme>" tabs of the Monte Carlo sheet (cells B19:B22):
# cost-effectiveness in multiples of GiveWell's benchmark
final_ce <- function(d) {
  people <- d$grant / d$cost
  deaths <- people * d$years * d$mort * d$effect
  initial <- deaths * d$moral / d$benchmark / d$grant
  initial * (1 + d$adj_over5) * (1 + d$adj_dev) * (1 + d$adj_other) * (1 + d$adj_grantee) *
    (1 + d$adj_funging + d$adj_leverage)
}
