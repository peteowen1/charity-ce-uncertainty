# Charity Cost-Effectiveness Uncertainty (GiveWell AMF Bednets)

Reproducible R rebuild and sensitivity analysis of GiveWell's Against Malaria Foundation (AMF) cost-effectiveness Monte Carlo model across all 8 country programmes (frozen GiveWell sheets, 28 Oct 2026).

Instead of wrapping GiveWell's summary point estimates in independent flat distributions, this repo reproduces GiveWell's exact formula run-by-run on GiveWell's own 5,000 simulation draws (`max |diff| < 1e-6` across all 8 programmes and matching the published 25th-75th percentiles to 2 decimal places), then tests what actually moves programme rankings and the probability of falling below GiveWell's **6x** funding bar.

> **How to read `x` (multiples of GiveWell's benchmark):** `1x` = GiveDirectly unconditional cash transfers to families in extreme poverty (~US$1,248 per DALY-equivalent under GiveWell's moral weights). Higher multiples mean more health/wellbeing impact per donor dollar (`6x` = GiveWell's AMF/malaria funding threshold used in these sheets; `10x` = GiveWell's broader top-charity bar).

Companion repo to [`givewell-lookback-audit`](https://github.com/peteowen1/givewell-lookback-audit), [`famine-early-warning-audit`](https://github.com/peteowen1/famine-early-warning-audit), and [`eyesight-cea-australia`](https://github.com/peteowen1/eyesight-cea-australia).

## Key Findings

1. **Correlated inputs barely change the distribution.** Linking net lifespan, effect size, and cost in Uganda (`rho = 0.3` to `0.6`) moves mean cost-effectiveness from `15.5x` to `15.1x-15.8x` and leaves the share of runs below GiveWell's 6x bar essentially unchanged (`22%` to `22%-23%`). See [`output/uganda-correlated.md`](analysis/amf-bednets/output/uganda-correlated.md).
2. **Choice of malaria mortality dataset moves rankings and funding-bar status far more than parameter correlations.** GiveWell's AMF model uses GBD 2019 alone, while its own Seasonal Malaria Chemoprevention (SMC) model blends GBD 2021 with UN IGME. Re-scoring AMF with GiveWell's own SMC-style 50/50 blend (GBD 2021 + UN IGME 2021):
   - **Chad** more than doubles from `4.6x` (72% below bar, rank 8) to `9.4x` (44% below bar, rank 7).
   - **Nigeria, GF states** rises from `17.2x` (rank 2) to `24.4x` (rank 1), overtaking Guinea (`22.8x` -> `21.8x`).
   - **Uganda** drops from rank 3 to rank 5 under the 2021 blend (`15.5x` -> `19.4x`), and down to `10.5x` (rank 6, 36% below 6x) under UN IGME 2019 alone.
3. **GiveWell's death-rate ranges include substantial staff judgement beyond source intervals.** Propagating GBD 2019's 95% interval, GiveWell's expert range for indirect deaths (`0.5-1.0` per direct death), and GiveWell's net-effect range through GiveWell's own formula produces a 25th-75th span `1.3x` (Chad) to `2.0x` (DRC) narrower than GiveWell's published Monte Carlo death-rate spread. See [`output/death-rate-range.md`](analysis/amf-bednets/output/death-rate-range.md).

## Summary Table: GiveWell AMF vs SMC-Style 2021 Blend

Cost-effectiveness in multiples of GiveWell's benchmark (5,000 runs per programme; funding bar = `6x`).

| Programme | GiveWell (GBD 2019) | GBD 2021 only | SMC-style 50/50 blend | Rank change | Share below 6x bar |
|---|---:|---:|---:|:---:|:---:|
| Guinea | 22.8x | 23.2x | 21.8x | 1 -> 2 | 12% -> 13% |
| Nigeria, GF states | 17.2x | 20.3x | 24.4x | 2 -> 1 | 20% -> 13% |
| Uganda | 15.5x | 28.6x | 19.4x | 3 -> 5 | 22% -> 17% |
| DRC | 14.7x | 16.2x | 19.4x | 4 -> 4 | 20% -> 14% |
| Nigeria, PMI states | 13.8x | 16.3x | 19.6x | 5 -> 3 | 25% -> 16% |
| Togo | 8.7x | 10.1x | 9.5x | 6 -> 6 | 51% -> 48% |
| South Sudan | 7.2x | 9.5x | 8.2x | 7 -> 8 | 53% -> 47% |
| Chad | 4.6x | 5.2x | 9.4x | 8 -> 7 | 72% -> 44% |

![AMF ranges under GiveWell GBD 2019 vs SMC-style 2021 blend](analysis/amf-bednets/output/07-ranges-smc-blend.png)

![AMF mean shift under SMC-style 2021 blend](analysis/amf-bednets/output/08-slope-smc-blend.png)

## Repository Structure

```text
analysis/amf-bednets/
  R/givewell_runs.R            # Pure functions: programmes(), read_runs(), read_summary(), final_ce()
  amf_first_look.R             # Reproduces GiveWell's 5,000 runs across all 8 programmes
  amf_correlated_uganda.R      # Tests input correlations and lognormal death-rate skew
  amf_death_rate_range.R       # Compares GiveWell's MC death-rate spread vs underlying source intervals
  amf_who_vs_gbd.R             # Swaps WHO World Malaria Report 2025 death counts for GBD
  amf_igme_under5.R            # Swaps UN IGME 1-59m cause-of-death rates for GBD 2019
  amf_blend_2021.R             # Applies GiveWell's SMC 50/50 GBD 2021 + UN IGME 2021 blend to AMF
  amf_charts.R                 # Generates 05-ranges-gbd-vs-un.png & 06-slope-gbd-to-un.png
  amf_charts_blend.R           # Generates 07-ranges-smc-blend.png & 08-slope-smc-blend.png
  make_manifest.R              # Generates SHA-256 manifest in data-raw/MANIFEST.md
  tests/
    run_tests.R                # Entry point for testthat verification suite
    testthat/                  # Exact run-by-run and published 25th-75th reconciliation tests
  output/                      # Generated tables (.md, .csv) and charts (.png)
data-raw/
  MANIFEST.md                  # Exact file sizes, SHA-256 hashes, and source download URLs
```

## Reproducing Locally

1. **Install R packages:** `readxl`, `testthat`, `ggplot2` (and `dplyr` / `tidyr` if regenerating charts).
2. **Download raw inputs:** Follow the URLs and folder paths in [`data-raw/MANIFEST.md`](data-raw/MANIFEST.md) (raw `.xlsx`/`.csv` exports are intentionally git-ignored).
3. **Run the verification test suite** from the repo root:
   ```bash
   Rscript analysis/amf-bednets/tests/run_tests.R
   ```
   This checks all 8 programmes against GiveWell's own `"Final cost-effectiveness"` column (`< 1e-6`), summary statistics (`Mean`, `Median`, `25th`, `75th`), and the published sensitivity-analysis ranges.
4. **Re-run any analysis script** from the repo root, e.g.:
   ```bash
   Rscript analysis/amf-bednets/amf_blend_2021.R
   Rscript analysis/amf-bednets/amf_charts_blend.R
   ```

## License

MIT (see [`LICENSE`](LICENSE)). Underlying GiveWell spreadsheets, WHO World Malaria Report tables, and UN IGME SDMX extracts remain subject to their respective source licences.
