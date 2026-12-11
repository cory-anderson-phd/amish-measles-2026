# All results, in order; run from the repository folder
# Minutes to run: 2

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
source("code/6_statements.R")

# Six digits, whole numbers untouched
results[3:5] <- lapply(results[3:5], function(x) ifelse(x == round(x), x, signif(x, 6)))
write.csv(results, "output/results.csv", row.names = FALSE, na = "")
