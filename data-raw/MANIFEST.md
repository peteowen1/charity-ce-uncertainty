# Raw data manifest

The raw files the AMF analysis reads, all downloaded 28 Oct 2026 and kept out of git. Check a copy
against its SHA-256 here before trusting a re-run: a different hash means a different file, even
with the same name. Written by `analysis/amf-bednets/make_manifest.R`.

Sources:

- `givewell-amf/`: GiveWell AMF cost-effectiveness sheet and its linked Monte Carlo sheet (CEA page, updated Sep 2026).
- `givewell-smc/`: GiveWell SMC cost-effectiveness sheet, subnational mortality analysis and mortality-inputs source sheet.
- `un-igme/`: UN IGME cause-of-death data (UNICEF SDMX dataflow CME_CAUSE_OF_DEATH, the data behind childmortality.org), 2019 and 2021 editions.
- `who-wmr/`: WHO World Malaria Report 2025, annex 4H.

Size in bytes; SHA-256 as 64 hex characters. Google Sheets exports are not byte-stable: a fresh
download of the same sheet can hash differently with identical contents, so compare values, not
hashes, when checking a GiveWell sheet against its URL.

| File | Bytes | SHA-256 |
|---|---|---|
| `givewell-amf/amf-cea-2026-10-28.xlsx` | 717,852 | `fd865c2ef1b733437d4d66265203ee79b02cfc5a395ac6a585793daec9c1a2d6` |
| `givewell-amf/amf-main-cea-2026-10-28.csv` | 19,111 | `d555c2be03e957125ae9cb5070fb5e4546efedbe1b817d406ecefb53d26b2204` |
| `givewell-amf/amf-monte-carlo-2026-10-28.xlsx` | 8,772,636 | `95d9f8d9315dcb4aa3d1e7c1bf9601deea7f33900a981c8777c93576fd354d77` |
| `givewell-smc/mortality-inputs-source-2026-10-28.xlsx` | 15,686,260 | `641e9c5c9ce819ab03d5a4758cf3338109ac0f858bf46501ff9d8e518c309e86` |
| `givewell-smc/smc-cea-2026-10-28.xlsx` | 440,877 | `ec59cef08f9776ab033836555feecdc969fe64b13e9eb0fcc9068bcfeee4406c` |
| `givewell-smc/smc-monte-carlo-2026-10-28.xlsx` | 9,106 | `cb951dac580f9291085538aaa66933173aea8a78d841abcc97cf959d68241af2` |
| `givewell-smc/subnational-mortality-2026-10-28.xlsx` | 122,946 | `ce5aae1d223d80997ea454814b79b5b9dc53dc95d54872af84c4790980850f13` |
| `un-igme/cme_cause_of_death_2019.csv` | 21,025,453 | `7eb4094a84e505fde31addc85b0fd03460e9dd8248582899e29bdd1d488c30af` |
| `un-igme/cme_cause_of_death_2021.csv` | 21,023,282 | `998720d87cfb3ac07b50f32020ff8b8fc4d3fb40a5c81afb1a28938833749dbd` |
| `who-wmr/wmr2025_annex_4h.xlsx` | 804,297 | `b412599f87fa0fa14dc64cb6d67e9250bac3fb5249ad44747a586cada970a85e` |

Download URLs:

- `givewell-amf/amf-cea-2026-10-28.xlsx`: <https://docs.google.com/spreadsheets/d/1VEtie59TgRvZSEVjfG7qcKBKcQyJn8zO91Lau9YNqXc/export?format=xlsx>
- `givewell-amf/amf-main-cea-2026-10-28.csv`: <https://docs.google.com/spreadsheets/d/1VEtie59TgRvZSEVjfG7qcKBKcQyJn8zO91Lau9YNqXc/export?format=csv&gid=1266854728>
- `givewell-amf/amf-monte-carlo-2026-10-28.xlsx`: <https://docs.google.com/spreadsheets/d/1IeuibUqfnFalIySVjb1H-B9hmyPDvW2qTZiC9jzHSSc/export?format=xlsx>
- `givewell-smc/mortality-inputs-source-2026-10-28.xlsx`: <https://docs.google.com/spreadsheets/d/1kQkG42-KrrzUI5n_oIkKgojR17Z6EBOEbY2wFhPDwSs/export?format=xlsx>
- `givewell-smc/smc-cea-2026-10-28.xlsx`: <https://docs.google.com/spreadsheets/d/1-wRh8CVwcCXWfvn4-n-A5owWG2LsbNuo0pGWLoqGd54/export?format=xlsx>
- `givewell-smc/smc-monte-carlo-2026-10-28.xlsx`: <https://docs.google.com/spreadsheets/d/15536LoQbmJ7z3U-MOWbd241rsCxstCI4TrzqbOmsTfo/export?format=xlsx>
- `givewell-smc/subnational-mortality-2026-10-28.xlsx`: <https://docs.google.com/spreadsheets/d/1Eet9pIrYpjl6l_6NQz7jYKcupPKr6xiwIGDzmkeyLf0/export?format=xlsx>
- `un-igme/cme_cause_of_death_2019.csv`: <https://sdmx.data.unicef.org/ws/public/sdmxapi/rest/data/UNICEF,CME_CAUSE_OF_DEATH,1.0/all?startPeriod=2019&endPeriod=2019> (header Accept: application/vnd.sdmx.data+csv;labels=both)
- `un-igme/cme_cause_of_death_2021.csv`: <https://sdmx.data.unicef.org/ws/public/sdmxapi/rest/data/UNICEF,CME_CAUSE_OF_DEATH,1.0/all?startPeriod=2021&endPeriod=2021> (header Accept: application/vnd.sdmx.data+csv;labels=both)
- `who-wmr/wmr2025_annex_4h.xlsx`: <https://cdn.who.int/media/docs/default-source/malaria/world-malaria-reports/wmr2025_annex_4h.xlsx?sfvrsn=723cb792_4>
