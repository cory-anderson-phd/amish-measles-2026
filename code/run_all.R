# All results, in order; run from the repository folder: Rscript code/run_all.R
# Minutes to run: about 2

source("code/setup.R")
source("code/0_build_counties.R")

counties  <- read("data/counties.csv")
cases     <- read("data/cases.csv")
neighbors <- read.csv("data/neighbors.csv", colClasses = "character")
counties$state <- factor(counties$state)
counties$band  <- bands(counties$amish, counties$population)

source("code/1_case_rates.R")
source("code/2_first_case.R")
source("code/3_coverage.R")
source("code/4_traditions.R")
source("code/5_checks.R")

# Summary: the numbers it quotes, as computed above
r <- "Results: From May 2026, most measles cases were in Amish-populated counties"
also("Summary", "Methods: Measles cases", c("Counties analyzed", "States analyzed, besides Washington, D.C."))
also("Summary", r, c("Percent of residents in Amish-populated counties", "Percent of cases in Amish-populated counties",
                     "Cases in Amish-populated counties", "Cases, 1 May to 25 December"))
also("Summary", "Results: Case rates rose with the Amish portion of a county's population", "Rate ratio, 5% or more")
also("Summary", "Results: Vaccination coverage data insufficiently explained measles report patterns",
     c("Mean published coverage (%), Amish 5% or more of residents", "Mean published coverage (%), counties without Amish"))
also("Summary", "Results: County Amish population better predicted measles cases",
     c("Spearman, coverage and outbreak size", "Spearman, Amish share and outbreak size",
       "Counties with Amish publishing 95% or more", "Counties with Amish publishing 95% or more, with a case",
       "Counties without Amish publishing under 90%", "Counties without Amish publishing under 90%, with a case"))

# In the order of the article and appendix; seven significant digits, whole numbers untouched
sections <- c("Summary", "Methods: Measles cases", "Methods: Amish and other Plain Anabaptist populations",
              "Methods: Published vaccination coverage", r, "Results: Case rates rose with the Amish portion of a county's population",
              "Results: Measles cases reached Amish-populated counties sooner",
              "Results: Vaccination coverage data insufficiently explained measles report patterns",
              "Results: County Amish population better predicted measles cases", "Results: Cases were less associated with other Plain Anabaptists",
              "Results: All but one county with 2,000 or more Amish have reported cases, albeit with a wide range", "Introduction and Discussion",
              "Appendix section 2. Measles cases", "Appendix section 2. Published vaccination coverage", "Appendix section 3. Statistical models and checks",
              "Table S1. Cases placed in a county, by state: states not analyzed", "Table S2. Plain Anabaptist groups in the counties analyzed",
              "Table S3. Counties analyzed, by Amish share of residents", "Table S4. Case rates with and without published vaccination coverage",
              "Table S5. Sensitivity analyses and further checks", "Table S5. Sensitivity analyses and further checks: time to a county's first case",
              "Table S6. Comparison of published coverage and Amish share as predictors", "Table S7. Cases and other Plain Anabaptist groups",
              "Table S8. The 30 counties with 2,000 or more Amish adherents")
stopifnot(setequal(sections, results$section))
results <- results[order(match(results$section, sections)), ]
results[3:5] <- lapply(results[3:5], function(x) ifelse(x == round(x), x, signif(x, 7)))
write.csv(results, "output/results.csv", row.names = FALSE, na = "")
