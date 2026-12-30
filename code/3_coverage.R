# Published vaccination coverage, and coverage against Amish share as predictors
# Results, fourth and fifth sections; figure 5; appendix tables S4 and S6

have <- droplevels(subset(counties, !is.na(coverage_2024_25)))
coverage <- have$coverage_2024_25
amish    <- have$amish > 0

s <- "Methods: Published vaccination coverage"
keep(s, "Counties with published 2024-25 coverage", nrow(have))
keep(s, "Percent of Amish adherents analyzed in these", pct(have$amish, counties$amish))

s <- "Appendix section 2. Published vaccination coverage"
keep(s, "Percent of cases in these", pct(have$cases, counties$cases))
keep(s, "Cases in these", sum(have$cases))
keep(s, "Counties with 2025-26 coverage substituted", sum(!is.na(have$coverage_2025_26)))

# Amish share alone, coverage alone, Amish share and coverage together; coverage per 5 points lower
have$lower <- -coverage / 5
amish_only    <- nb("band", have)
coverage_only <- nb("lower", have)
both          <- nb("band + lower", have)

# 2025-26 coverage where the state published it
newer <- have
newer$lower <- -ifelse(is.na(have$coverage_2025_26), coverage, have$coverage_2025_26) / 5
newer <- nb("band + lower", newer)

s <- "Results: Vaccination coverage data insufficiently explained measles report patterns"
mean_coverage <- tapply(coverage, have$band, mean)
keep(s, "Mean published coverage (%), Amish 5% or more of residents", mean_coverage[["5% or more"]])
keep(s, "Mean published coverage (%), counties without Amish", mean_coverage[["none"]])
keep_ratios(s, "Rate ratio, coverage not in model", ratios(amish_only, "band5% or more", z = z95))
keep_ratios(s, "Rate ratio, coverage in model", ratios(both, "band5% or more", z = z95))
keep_ratios(s, "Rate ratio, 5 points lower coverage, Amish share in model", ratios(both, "lower", z = z95))

s <- "Table S4. Case rates with and without published vaccination coverage"
keep_ratios(s, "Rate ratio, those counties, coverage not in model", ratios(amish_only, "band", z = z95))
keep_ratios(s, "Rate ratio, 2024-25 coverage in model", ratios(both, "band", z = z95))
keep_ratios(s, "Rate ratio, 2025-26 coverage where published", ratios(newer, "band", z = z95))
keep_ratios(s, "Rate ratio per 5 points lower coverage, 2024-25", ratios(both, "lower", z = z95))
keep_ratios(s, "Rate ratio per 5 points lower coverage, 2025-26 where published", ratios(newer, "lower", z = z95))
keep_ratios(s, "Rate ratio per 5 points lower coverage, Amish share not in model", ratios(coverage_only, "lower", z = z95))

# Fit: coverage and Amish share added to state effects alone, then to one another; coverage also in five bands
have$cov_band <- cut(coverage, c(-Inf, 80, 85, 90, 95, Inf), right = FALSE)
states_only <- nb("1", have)
s <- "Table S6. Comparison of published coverage and Amish share as predictors"
keep(s, "Likelihood ratio statistic, coverage bands added to state effects (4 df)", lr_test(states_only, nb("cov_band", have))[["stat"]])
keep(s, "Likelihood ratio statistic, Amish bands added to state effects (4 df)", lr_test(states_only, amish_only)[["stat"]])
keep(s, "Likelihood ratio statistic, coverage added to Amish bands (1 df)", lr_test(amish_only, both)[["stat"]])
keep(s, "Likelihood ratio statistic, Amish bands added to coverage (4 df)", lr_test(coverage_only, both)[["stat"]])

# Outbreak size, as in Kumar et al.: cases less known imported cases, counties with a case
have$imported      <- tally(start, end, "imported", fips = have$fips)
have$imported_2025 <- tally("2025-01-01", "2025-12-31", "imported", fips = have$fips)
size <- pmax(0, have$cases - have$imported)
hit  <- have$cases > 0
share <- 100 * have$amish / have$population
spearman <- function(x, y) cor.test(x, y, method = "spearman", exact = FALSE)[c("estimate", "p.value")]
net <- function(x) resid(lm(rank(x[hit]) ~ have$state[hit]))   # ranks net of state means; correlated by Pearson
keep(s, "Counties with a case and published coverage", sum(hit))
keep(s, "Known imported cases set aside", sum(have$imported[hit]))
keep(s, c("Spearman, coverage and outbreak size", "P, coverage and outbreak size"), unlist(spearman(coverage[hit], size[hit])))
keep(s, c("Spearman, Amish share and outbreak size", "P, Amish share and outbreak size"), unlist(spearman(share[hit], size[hit])))
keep(s, "Spearman within states, coverage and outbreak size", cor(net(coverage), net(size)))
keep(s, "Spearman within states, Amish share and outbreak size", cor(net(share), net(size)))
size_2025 <- pmax(0, have$cases_2025 - have$imported_2025)
hit_2025  <- have$cases_2025 > 0
keep(s, "Counties with a case in 2025 and published coverage", sum(hit_2025))
keep(s, c("Spearman, coverage and outbreak size, 2025", "P, coverage and outbreak size, 2025"), unlist(spearman(coverage[hit_2025], size_2025[hit_2025])))
keep(s, c("Spearman, Amish share and outbreak size, 2025", "P, Amish share and outbreak size, 2025"), unlist(spearman(share[hit_2025], size_2025[hit_2025])))

# Cases in the counties with Amish adherents and in an equal number of counties with the lowest coverage
# Ties in coverage are broken by file (FIPS) order, as in the main pipeline that produced the article's numbers.
# Figure 5A's curve (below) breaks ties by population, as its legend says. Breaking ties by population here would give
# 40.2% of cases (12.0% of residents) nationally and 69.0% (22.5%) within states, against 40.2% (11.8%) and 69.6% (22.3%).
k   <- sum(amish)
low <- rank(coverage, ties.method = "first") <= k
low_within <- ave(coverage, have$state, FUN = function(x) rank(x, ties.method = "first")) <= ave(as.numeric(amish), have$state, FUN = sum)
keep(s, "Counties with Amish adherents and published coverage", k)
capture <- data.frame(counties = c("with Amish adherents", "lowest coverage, ranked nationally", "lowest coverage, ranked within states"),
                      cases = sapply(list(amish, low, low_within), function(i) sum(have$cases[i])),
                      percent_cases = sapply(list(amish, low, low_within), function(i) pct(have$cases[i], have$cases)),
                      percent_residents = sapply(list(amish, low, low_within), function(i) pct(have$population[i], have$population)),
                      counties_with_case = sapply(list(amish, low, low_within), function(i) sum(hit[i])))
for (i in 1:3) {
  keep(s, paste0(c("Cases", "Percent of cases", "Percent of residents", "Counties with a case"), ", counties ", capture$counties[i]),
       unlist(capture[i, -1]))
}

# Counties with Amish publishing 95% or more; counties without Amish publishing under 90%
met  <- amish & coverage >= 95
over <- !amish & coverage < 90
keep(s, c("Counties with Amish publishing 95% or more", "Counties with Amish publishing 95% or more, with a case"), c(sum(met), sum(met & hit)))
keep(s, c("Counties without Amish publishing under 90%", "Counties without Amish publishing under 90%, with a case"), c(sum(over), sum(over & hit)))

# Results, fifth section: the numbers it quotes from table S6
also("Results: County Amish population better predicted measles cases", s, c(
  "Likelihood ratio statistic, coverage bands added to state effects (4 df)", "Likelihood ratio statistic, Amish bands added to state effects (4 df)",
  "Counties with a case and published coverage", "Spearman, coverage and outbreak size", "P, coverage and outbreak size",
  "Spearman, Amish share and outbreak size", "P, Amish share and outbreak size", "Spearman within states, coverage and outbreak size",
  "Spearman within states, Amish share and outbreak size", "Spearman, coverage and outbreak size, 2025", "Spearman, Amish share and outbreak size, 2025",
  "Counties with Amish adherents and published coverage", "Percent of cases, counties with Amish adherents", "Percent of residents, counties with Amish adherents",
  "Percent of cases, counties lowest coverage, ranked nationally", "Percent of cases, counties lowest coverage, ranked within states",
  "Percent of residents, counties lowest coverage, ranked within states", "Counties with Amish publishing 95% or more",
  "Counties with Amish publishing 95% or more, with a case", "Counties without Amish publishing under 90%",
  "Counties without Amish publishing under 90%, with a case"))

# Figure 5: cumulative share of cases as counties are added by Amish share (highest first) or coverage (lowest first)
by_amish    <- order(-share, -have$amish, -have$population)
by_coverage <- order(coverage, -have$population)
write.csv(data.frame(counties = seq_len(nrow(have)), amish = 100 * cumsum(have$cases[by_amish]) / sum(have$cases),
                     lowest_coverage = 100 * cumsum(have$cases[by_coverage]) / sum(have$cases)),
          "output/fig5a_capture_curve.csv", row.names = FALSE)
write.csv(capture, "output/fig5b_capture_shares.csv", row.names = FALSE)

# Discussion: counties meeting 95%; Seneca County, New York
s <- "Introduction and Discussion"
keep(s, "Percent of counties with Amish (and published coverage) publishing 95% or more", 100 * mean(coverage[amish] >= 95))
seneca <- counties$fips == "36099"
keep(s, c("Published coverage (%), Seneca County, New York", "Cases, Seneca County, New York", "Rank by cases, Seneca County, New York"),
     c(counties$coverage_2024_25[seneca], counties$cases[seneca], sum(counties$cases > counties$cases[seneca]) + 1))
