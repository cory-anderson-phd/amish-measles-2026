Predicting measles cases in U.S. counties in 2026—percent Amish versus published vaccination coverage: a national ecological study
====================================================================================================

Data and R code for the article and its supplementary appendix. Measles cases run to 25 December
2026.

To run
------

From the repository folder, Rscript code/run_all.R; or open amish-measles-2026.Rproj in RStudio and
run source("code/run_all.R"). Written for R 4.6.0 with MASS (7.3-65), survival (3.8-6) and sandwich
(3.1-2).

The first script rebuilds data/counties.csv, cases.csv and neighbors.csv from the files in
data/sources/; the others write output/.

How this copy relates to the article
------------------------------------

The article’s numbers come from the author’s main analysis pipeline (not in this repository), run on
archived copies of the same sources. This copy recomputes them from the public sources in shorter
form. Results in output/results.csv were verified against the values and tables recorded in the
main pipeline and all are the same. Known differences:

- Ties in coverage. Where counties with Amish adherents are compared to an equal number of counties
  with the lowest published coverage (Results; table S6; figure 5B), counties with the same coverage
  are taken in file (FIPS) order, as in the main pipeline. Figure 5A’s curve breaks such ties by
  population, as its legend conveys. See the note in 3_coverage.R.
- Rounding. results.csv retains seven significant digits but the article rounds. Two numbers in the
  article were sourced from unrounded runs and match this copy to four decimals: the neighbor
  model’s top band, 108.4981 (43.1056-273.0931), and the lower bound with cases to 30 November,
  59.4958.
- Confidence intervals. The main pipeline multiplied standard errors by 1.96 in some models and by
  1.959964 in others; this copy does the same (setup.R). The difference does not show at the
  decimals reported.

Code
----

File in code/        For
----------------------------------------------------------------------------------------------------
run_all.R            All results, in order; writes output/results.csv
setup.R              Packages, dates, functions
0_build_counties.R   County, case and neighbor files, from the sources; Methods; appendix section 2;
                     table S1
1_case_rates.R       Cases and case rates by Amish share of residents; counties with 2,000 or more
                     Amish; figures 1, 2 and 3; tables S3 and S8
2_first_case.R       Time to first case (Cox models); figure 4; table S5, time to first case
3_coverage.R         Published vaccination coverage; coverage and Amish share compared as
                     predictors; figure 5; tables S4 and S6
4_traditions.R       Other Plain Anabaptist groups; tables S2 and S7
5_checks.R           Sensitivity analyses and further checks, Moran’s I, Amish projected to 2026;
                     appendix section 3; table S5

Output
------

File in output/           Contents
----------------------------------------------------------------------------------------------------
results.csv               Every number in the article and appendix, one row per number (section,
                          result, value, low, high). Sections follow the article’s headings
                          (Summary, Methods, Results, Introduction and Discussion) and the appendix
                          sections and tables S1 to S8; numbers the Summary and Results quote from
                          the tables are repeated under those headings.
fig1_counties.csv         Figure 1: Amish share of residents and cases per 100,000 residents, by
                          county
fig2_cases_by_week.csv    Figure 2: cases per week (Sunday to Saturday), counties with and without
                          Amish adherents
fig3_bands.csv            Figure 3: shares of residents and cases, rate ratios and mean published
                          coverage, by band
fig4_first_case.csv       Figure 4: cumulative percent of counties reporting a first case, by band
                          and day
fig5a_capture_curve.csv, fig5b_capture_shares.csv
                          Figure 5: share of cases as counties are added in ranked order; shares of
                          cases and residents in the selected counties
table_s1.csv, table_s3.csv, table_s8.csv
                          Tables S1, S3 and S8 in full; the numbers of the other tables are in
                          results.csv

Data
----

File in data/   Contents
--------------------------------------------------------------------------------------------
counties.csv    The 2,361 counties analyzed, in 37 states and Washington, D.C.
cases.csv       Cases by day and county, from the tracker; county blank where none was given
neighbors.csv   Adjacent counties, including those in states not analyzed

counties.csv

Column                    Meaning
-----------------------------------------------------------------------------------
fips, county, state       County
population                Residents, 2020
cases                     Cases, 1 May to 25 December 2026
cases_2026, cases_2025    Cases, 1 January to 25 December 2026; all of 2025
first_case                First case since 1 May
reported                  1 = any case since 1 May
days                      Days from 1 May to first case, or to 25 December
amish to intentionalist   Adherents, 2020, by Plain Anabaptist group
coverage_2024_25, coverage_2025_26
                          Published vaccination coverage (%)
rural_urban               Rural-Urban Continuum Code, 1 (metropolitan) to 9 (rural)

cases.csv: date, state, fips (blank where the tracker gives no county), cases (reported cases),
imported (known imported cases among them).

Thirteen states left a quarter or more of their 2026 cases without a county and are not analyzed:
Alabama, Alaska, Iowa, Louisiana, Maryland, Massachusetts, Nebraska, New Jersey, Oklahoma, Oregon,
Tennessee, Utah and Virginia.

Sources
-------

File in data/sources/     Source
----------------------------------------------------------------------------------------------------
measles_tracker.csv       Johns Hopkins measles tracker (Ahmadi et al. 2025), county series,
                          https://github.com/CSSEGISandData/measles_data, upload of 25 December 2026
                          (commit 8167dfda09; data to 25 December 2026), CC BY 4.0
measles_tracker_detailed.csv
                          The same upload, county series by case type, CC BY 4.0; used for known
                          imported cases
plain_anabaptist_adherents_2020.csv, plain_anabaptist_groups.csv
                          2020 U.S. Religion Census (Grammich et al. 2023),
                          https://coryanderson.org/county-level-contributions-to-the-u-s-religion-census/,
                          with the Groffdale Mennonite Conference added
population_2020.csv       2020 Census, county residents
coverage_2024_25.csv      Dong et al. (2025), as extended,
                          https://github.com/CSSEGISandData/MMR_data
coverage_2025_26.csv      State health departments: Indiana, Minnesota, Pennsylvania, Texas,
                          Wisconsin
rural_urban_codes.csv     U.S. Department of Agriculture, 2023; Connecticut, 2013
county_adjacency.txt      U.S. Census Bureau, 2010
amish_projection.csv      Thiehoff and Anderson (2026), mid-level scenario (poster, Population
                          Association of America annual meeting, May 2026)
