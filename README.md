# EqualStrength Majority Survey (EMaS): data cleaning code

R code that turns the raw EMaS survey and IAT data into the published dataset.

EMaS was collected in ten countries (Belgium, Czechia, Germany, Hungary, Ireland, the Netherlands, Spain, Switzerland, the United Kingdom and the United States). It combines a factorial survey experiment, three list experiments and an Implicit Association Test (IAT), and focuses on attitudes towards Black, Muslim and Roma minorities. The European data were collected from March to June 2025, the US data from December 2025 to February 2026.

## Status

The final dataset, codebook and technical report will be published on the ISSDA Dataverse and are under embargo until [date]. For questions about data access, see Contact below.

The code may still change. Each release of this repository is archived with its own DOI.

## Data

The raw data cannot be shared, to protect respondents' anonymity, so this repository contains the code only. Compared with the raw data, the final dataset:

- has no open-ended comments
- has no postcodes; these are replaced by regional codes (NUTS3 for the EU and Switzerland, ITL for the UK, counties for the US)
- has no technical, quota or browser variables

## How to run

1. Install R (developed with R 4.3.3). The scripts use `pacman` and install missing packages themselves.
2. Place the input files in the folders listed below.
3. Open `EmaS Raw Archiving.Rproj` in RStudio (or set the working directory to this folder) and run:

```r
source("00_run_all.R")
```

## Scripts

| Script | What it does |
|---|---|
| `00_run_all.R` | Runs scripts 01 to 08 in order |
| `01_import_data.R` | Reads and merges the SoSci Survey exports; drops respondents who never started |
| `02_rename_variables.R` | Keeps interview cases; renames variables |
| `03_create_variables.R` | Creates IDs, attention checks, factorial and list experiment variables, quality and repeated-attempt flags, and regional codes from postcodes |
| `04_link_iat.R` | Scores the IAT from the raw MIND.set files, checks each score against the survey entry, and adds the IAT variables to all rows of that entry |
| `05_transform_to_numeric.R` | Converts text variables to numeric codes |
| `06_drop_and_order.R` | Drops raw, technical and identifying variables (including postcodes and open text); orders columns |
| `07_extending_data.R` | Copies respondent-level values to all rows of a respondent; drops non-starters |
| `08_export_data.R` | Writes `clean_data/emas_numeric.csv` |

## Input files

**Restricted (not included)**

- `raw_data/`: SoSci Survey exports, one file per project (`data_<project>_....csv`, tab-delimited, UTF-16)
- `iat_data/`: MIND.set result files (`results_<testId>.csv`), `IDs_IAT.csv` and `TestId_table.csv`

**Public lookup files (download from the source)**

| File | Source |
|---|---|
| `eu_postcodes/PCODE_2025_NUTS-2024_v2.0.csv` | Eurostat TERCET postcode–NUTS files: https://gisco-services.ec.europa.eu/tercet/flat-files |
| `eu_postcodes/pc2020_UK_NUTS-2021_v.3.0.csv` | Eurostat TERCET (as above) |
| `uk_postcodes/Data/ONSPD_FEB_2024_UK.csv` and `uk_postcodes/Documents/LAD23_LAU121_ITL321_ITL221_ITL121_UK_LU.xlsx` | ONS Postcode Directory, February 2024: https://geoportal.statistics.gov.uk/datasets/e14b1475ecf74b58804cf667b6740706/about. Unzip the download into `uk_postcodes/`; both files are in it. |
| `us_zipcodes/HUD-USPS ZIP Crosswalk/ZIP-County/ZIP_COUNTY_122024.xlsx` | HUD-USPS ZIP Crosswalk Files: https://www.datalumos.org/datalumos/project/219325/version/V2/view?path=/datalumos/219325/fcr:versions/V2 |

## Main processing steps

- **Regional codes.** Postcodes are linked to regions with a modal rule: if a postcode covers more than one region, the most common region is used. Only partial postcodes were collected in Ireland, the Netherlands and the UK. For UK codes, `uk_entropy` and `uk_dominant_share` show how uncertain the assignment is.
- **IAT.** D-scores follow Greenwald, Nosek and Banaji (2003), with a built-in error penalty, for all ten countries. Positive `iat_D` values mean a preference for the majority group.
  - Each IAT run is linked to its survey entry through the survey project and case number. If an entry has several complete runs, the first one is kept.
  - Runs that were not finished, were aborted, or were not live runs are excluded.
  - Trials over 10,000 ms are removed. Runs with more than 10% of trials under 300 ms, or with a missing block, get no score.
  - A score is kept only if it is not a pretest case, and if its country, language and IAT version match the survey entry (`exp_group_iat`). Only the first valid IAT per respondent (`panel_id`) is kept.
  - Unusual test durations and IATs started long before or after the survey are flagged (`iat_duration_outlier`, `iat_timing_flag`), not excluded.
  - No survey rows are removed. `iat_status` gives the reason when a respondent has no score.
  - The settings for these rules are at the top of `04_link_iat.R`. The script saves the numbers left after each step to `iat_data/iat_exclusion_flow.csv` and `iat_data/iat_link_flow.csv`.
- **Quality variables.** Script 03 creates the attention check, flags for straight-lining (`factorial_identical_response`, `factorial_all_middle`) and flags for respondents who entered the survey more than once (`multiple_attempts`, `additional_attempt`, `attempt_num`, `total_attempt`).

## Output

`clean_data/emas_numeric.csv` is in long format. Each respondent has one base row (`questionnaire_type = 1`) and one row for each factorial profile, including the attention check. Respondent-level values are copied from the base row to the factorial rows. `id` identifies a survey session and `panel_id` a panel member. Variables and codes are described in the technical report and codebook.

## Citation

Dataset: [ISSDA citation and DOI, after the embargo]

## Licence

The code is released under the MIT License (see `LICENSE`). The licence covers the code only, not the data or the third-party lookup files.

## Funding

This project received funding from the European Union's Horizon Europe programme under grant agreement No 101094527 (EqualStrength). The US data collection was also supported by the Dutch Research Council (NWO, 016.Vidi.185.041).

## Contact

Ely Strömberg, University of Amsterdam, e.o.stromberg@uva.nl
