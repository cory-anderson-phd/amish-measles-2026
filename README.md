# Measles in the United States in 2026 concentrated in counties where the Amish live

Data and R code for the article.

## To run

Open `amish-measles-2026.Rproj` in RStudio, then run `source("code/run_all.R")`. Takes about two minutes. Packages: MASS, survival, sandwich.

## Code

| File | For |
|---|---|
| `run_all.R` | All results, in order |
| `setup.R` | Packages, dates, functions |
| `0_build_counties.R` | County file, from the sources |
| `1_case_rates.R` | Case rates by Amish share of residents; Figs. 1–3, Extended Data Tables 1 and 4 |
| `2_first_case.R` | Days to first case; Fig. 4, Extended Data Table 2 |
| `3_coverage.R` | Published vaccination coverage; Fig. 3c, Extended Data Table 1 |
| `4_traditions.R` | Other Plain Anabaptist traditions; Fig. 5, Extended Data Tables 3 and 6 |
| `5_checks.R` | Robustness checks; Extended Data Table 2, Supplementary Table 1 |
| `6_statements.R` | Public statements on who fell ill; Extended Data Table 5 |

## Data

| File | Contents |
|---|---|
| `counties.csv` | The 2,391 counties analyzed |
| `cases.csv` | Cases by day; county blank where none was reported |
| `neighbors.csv` | Adjacent counties |
| `articles.csv` | News articles and official documents, with coding of public statements |

**`counties.csv`**

| Column | Meaning |
|---|---|
| `fips`, `county`, `state` | County |
| `population` | Residents, 2020 |
| `cases` | Cases, 1 May to 4 December 2026 |
| `cases_2026`, `cases_2025` | Cases, 1 January to 4 December 2026; all of 2025 |
| `first_case` | First case since 1 May |
| `reported` | 1 = any case since 1 May |
| `days` | Days from 1 May to first case, or to 4 December |
| `amish` … `intentionalist` | Adherents, 2020, by tradition |
| `coverage_2024_25`, `coverage_2025_26` | Published vaccination coverage (%) |
| `rural_urban` | Rural-Urban Continuum Code, 1 (metropolitan) to 9 (rural) |

**`articles.csv`**

| Column | Meaning |
|---|---|
| `date_published`, `publication`, `article_title`, `link` | Article |
| `last_accessed` | 10 December 2026 if the link still opened, otherwise the date posted to Plain-People-in-the-News or, if never posted, the date read |
| `found_in` | Plain-People-in-the-News, web searches, or both |
| `state`, `speaker`, `organization` | Who made the statement; a row per statement |
| `code` | Whether cases were among Plain Anabaptists. "No statement" = none in article; "Duplicate" = statement coded under another link |

## Sources

| File in `data/sources/` | Source |
|---|---|
| `measles_tracker.csv` | Johns Hopkins measles tracker (Ahmadi et al. 2025), https://github.com/CSSEGISandData/measles_data, to 4 December 2026, CC BY 4.0 |
| `plain_anabaptist_adherents_2020.csv`, `plain_anabaptist_groups.csv` | 2020 US Religion Census (Grammich et al. 2023), https://coryanderson.org/county-level-contributions-to-the-u-s-religion-census/, with the Groffdale Conference added |
| `population_2020.csv` | 2020 Census, county residents |
| `coverage_2024_25.csv` | Dong et al. (2025), as extended, https://github.com/CSSEGISandData/MMR_data |
| `coverage_2025_26.csv` | State health departments: Indiana, Minnesota, Pennsylvania, Texas, Wisconsin |
| `rural_urban_codes.csv` | US Department of Agriculture, 2023; Connecticut, 2013 |
| `county_adjacency.txt` | US Census Bureau, 2010 |
| `amish_projection.csv` | Thiehoff and Anderson (2026), mid-level scenario |

## Results

`output/results.csv` holds the article’s numbers, by section. Running the code also writes the figures' and tables' data to `output/`.
