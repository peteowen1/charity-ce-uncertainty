# Verification check: the published 25th-75th range in GiveWell's main AMF sheet is a
# summary of the Monte Carlo sheet's 5,000 runs, so the two must agree. The published row is
# "Final cost-effectiveness estimate, 25th and 75th percentiles" on the "Sensitivity analysis" tab;
# its values sit on the next row as (25th, best guess, 75th) triples, one per programme. Skips if the sheets are missing.
root <- normalizePath(file.path(testthat::test_path(), "..", "..", "..", ".."))
source(file.path(root, "analysis", "amf-bednets", "R", "givewell_runs.R"))
mc_path <- file.path(root, "data-raw", "givewell-amf", "amf-monte-carlo-2026-10-28.xlsx")
cea_path <- file.path(root, "data-raw", "givewell-amf", "amf-cea-2026-10-28.xlsx")
skip_if_not(file.exists(mc_path) && file.exists(cea_path), "GiveWell AMF sheets not downloaded")

sens <- suppressMessages(readxl::read_excel(cea_path, sheet = "Sensitivity analysis", col_names = FALSE,
                                            col_types = "text", .name_repair = "minimal"))
label_row <- which(startsWith(sens[[1]], "Final cost-effectiveness estimate, 25th and 75th"))
cols <- seq(6, by = 3, length.out = 8)  # first column of each programme's triple (F, I, L, ...)
country <- unlist(sens[2, cols])
sub_head <- unlist(sens[3, cols])
prog <- ifelse(country == "Nigeria", paste0("Nigeria, ", sub_head), country)
p25 <- as.numeric(unlist(sens[label_row + 1, cols]))
p75 <- as.numeric(unlist(sens[label_row + 1, cols + 2]))

test_that("the published range row is found once, with 8 programmes", {
  expect_length(label_row, 1)
  expect_setequal(prog, programmes(mc_path))
  expect_true(all(is.finite(p25) & is.finite(p75) & p25 < p75))
})

for (i in seq_along(prog)) {
  test_that(paste0(prog[i], ": published 25th-75th matches the Monte Carlo summary to 2 dp"), {
    sm <- read_summary(mc_path, prog[i])
    expect_equal(round(p25[i], 2), round(sm[["25th Pctl"]], 2))
    expect_equal(round(p75[i], 2), round(sm[["75th Pctl"]], 2))
  })
}
