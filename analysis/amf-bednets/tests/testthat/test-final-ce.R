# Verification check: GiveWell's formula, run on GiveWell's own 5,000 draws,
# must give GiveWell's own answer for every AMF programme. Needs the frozen sheets in
# data-raw/givewell-amf/ (git-ignored; hashes in data-raw/MANIFEST.md). Skips if they are missing.
root <- normalizePath(file.path(testthat::test_path(), "..", "..", "..", ".."))
source(file.path(root, "analysis", "amf-bednets", "R", "givewell_runs.R"))
mc_path <- file.path(root, "data-raw", "givewell-amf", "amf-monte-carlo-2026-10-28.xlsx")
cea_csv <- file.path(root, "data-raw", "givewell-amf", "amf-main-cea-2026-10-28.csv")
skip_if_not(file.exists(mc_path) && file.exists(cea_csv), "GiveWell AMF sheets not downloaded")

progs <- programmes(mc_path)

# Published point estimates: row "Final cost-effectiveness estimate" of the main CEA, one column per programme
cea <- utils::read.csv(cea_csv, header = FALSE, colClasses = "character")
point_row <- which(grepl("^Final cost-effectiveness estimate", cea[[5]]))[1]
first <- which(cea[2, ] == "Chad")
point <- as.numeric(cea[point_row, first:(first + 7)])
names(point) <- c("Chad", "DRC", "Guinea", paste0("Nigeria, ", cea[3, first + 3:4]), "South Sudan", "Togo", "Uganda")

test_that("the sheet has the 8 programmes the plan expects", {
  expect_setequal(progs, c("Chad", "DRC", "Guinea", "Nigeria, GF states", "Nigeria, PMI states",
                           "South Sudan", "Togo", "Uganda"))
  expect_setequal(names(point), progs)
})

for (p in progs) {
  test_that(paste0(p, ": final_ce() reproduces GiveWell's runs and summary"), {
    s <- read_runs(mc_path, p)
    expect_equal(nrow(s), 5000)
    mine <- final_ce(s)
    # run by run, against GiveWell's own "Final cost-effectiveness" column
    expect_lt(max(abs(mine - s$gw_final)), 1e-6)
    # against GiveWell's summary block for the same runs (R's default quantile method matches it)
    sm <- read_summary(mc_path, p)
    expect_equal(mean(mine), sm[["Mean"]], tolerance = 1e-6)
    expect_equal(median(mine), sm[["Median"]], tolerance = 1e-6)
    expect_equal(unname(quantile(mine, 0.25)), sm[["25th Pctl"]], tolerance = 1e-6)
    expect_equal(unname(quantile(mine, 0.75)), sm[["75th Pctl"]], tolerance = 1e-6)
    # against the published point estimate: the first-look bar (mean within 0.6 of it)
    expect_lt(abs(mean(mine) - point[[p]]), 0.6)
  })
}
