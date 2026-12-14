# Writes data-raw/MANIFEST.md: size and SHA-256 of every raw file the AMF analysis reads, so the
# frozen 28 Oct 2026 copies can be told apart from any later GiveWell update.
# The files themselves stay git-ignored. Run from the repo root.
# Re-running it on unchanged files gives an identical MANIFEST.md (no timestamps in the output).
folders <- c("givewell-amf", "givewell-smc", "un-igme", "who-wmr")
source_of <- c(
  "givewell-amf" = "GiveWell AMF cost-effectiveness sheet and its linked Monte Carlo sheet (CEA page, updated Sep 2026).",
  "givewell-smc" = "GiveWell SMC cost-effectiveness sheet, subnational mortality analysis and mortality-inputs source sheet.",
  "un-igme" = "UN IGME cause-of-death data (UNICEF SDMX dataflow CME_CAUSE_OF_DEATH, the data behind childmortality.org), 2019 and 2021 editions.",
  "who-wmr" = "WHO World Malaria Report 2025, annex 4H."
)
# Download URL of each file, taken from the 28 Oct 2026 download commands. Checked 11 Nov 2026: the
# main-CEA CSV and the WHO annex re-download byte-identical; Google's xlsx exports are not
# byte-stable, so a re-export of the AMF sheet had a new hash but the same tabs and values.
gs <- function(id, fmt = "xlsx") sprintf("https://docs.google.com/spreadsheets/d/%s/export?format=%s", id, fmt)
sdmx <- function(yr) sprintf(paste0("https://sdmx.data.unicef.org/ws/public/sdmxapi/rest/data/UNICEF,CME_CAUSE_OF_DEATH,1.0/all",
                                    "?startPeriod=%s&endPeriod=%s (header Accept: application/vnd.sdmx.data+csv;labels=both)"), yr, yr)
url_of <- c(
  "givewell-amf/amf-cea-2026-10-28.xlsx" = gs("1VEtie59TgRvZSEVjfG7qcKBKcQyJn8zO91Lau9YNqXc"),
  "givewell-amf/amf-main-cea-2026-10-28.csv" = gs("1VEtie59TgRvZSEVjfG7qcKBKcQyJn8zO91Lau9YNqXc", "csv&gid=1266854728"),
  "givewell-amf/amf-monte-carlo-2026-10-28.xlsx" = gs("1IeuibUqfnFalIySVjb1H-B9hmyPDvW2qTZiC9jzHSSc"),
  "givewell-smc/mortality-inputs-source-2026-10-28.xlsx" = gs("1kQkG42-KrrzUI5n_oIkKgojR17Z6EBOEbY2wFhPDwSs"),
  "givewell-smc/smc-cea-2026-10-28.xlsx" = gs("1-wRh8CVwcCXWfvn4-n-A5owWG2LsbNuo0pGWLoqGd54"),
  "givewell-smc/smc-monte-carlo-2026-10-28.xlsx" = gs("15536LoQbmJ7z3U-MOWbd241rsCxstCI4TrzqbOmsTfo"),
  "givewell-smc/subnational-mortality-2026-10-28.xlsx" = gs("1Eet9pIrYpjl6l_6NQz7jYKcupPKr6xiwIGDzmkeyLf0"),
  "un-igme/cme_cause_of_death_2019.csv" = sdmx(2019),
  "un-igme/cme_cause_of_death_2021.csv" = sdmx(2021),
  "who-wmr/wmr2025_annex_4h.xlsx" = "https://cdn.who.int/media/docs/default-source/malaria/world-malaria-reports/wmr2025_annex_4h.xlsx?sfvrsn=723cb792_4"
)
files <- unlist(lapply(folders, function(f) list.files(file.path("data-raw", f), full.names = TRUE)))
stopifnot(length(files) > 0)
sha <- vapply(files, function(p) digest::digest(file = p, algo = "sha256"), "")
size <- file.size(files)
rel <- sub("^data-raw/", "", files)
missing_url <- setdiff(rel, names(url_of))
if (length(missing_url)) stop("No download URL recorded for: ", paste(missing_url, collapse = ", "))
lines <- c(
  "# Raw data manifest",
  "",
  "The raw files the AMF analysis reads, all downloaded 28 Oct 2026 and kept out of git. Check a copy",
  "against its SHA-256 here before trusting a re-run: a different hash means a different file, even",
  "with the same name. Written by `analysis/amf-bednets/make_manifest.R`.",
  "",
  "Sources:",
  "",
  sprintf("- `%s/`: %s", folders, source_of[folders]),
  "",
  "Size in bytes; SHA-256 as 64 hex characters. Google Sheets exports are not byte-stable: a fresh",
  "download of the same sheet can hash differently with identical contents, so compare values, not",
  "hashes, when checking a GiveWell sheet against its URL.",
  "",
  "| File | Bytes | SHA-256 |",
  "|---|---|---|",
  sprintf("| `%s` | %s | `%s` |", rel, format(size, big.mark = ",", trim = TRUE), sha),
  "",
  "Download URLs:",
  "",
  sprintf("- `%s`: <%s>%s", rel, sub(" .*$", "", url_of[rel]), sub("^[^ ]+", "", url_of[rel]))
)
writeLines(lines, "data-raw/MANIFEST.md")
cat(sprintf("%d files hashed into data-raw/MANIFEST.md\n", length(files)))
