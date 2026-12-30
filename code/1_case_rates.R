# Case rates by Amish share of residents
# Results, first two sections and the last; figures 1-3; appendix tables S3 and S8

amish_populated <- counties$amish > 0

s <- "Results: From May 2026, most measles cases were in Amish-populated counties"
keep(s, "Cases, 1 May to 25 December", sum(counties$cases))
keep(s, "Cases in Amish-populated counties", sum(counties$cases[amish_populated]))
keep(s, "Percent of cases in Amish-populated counties", pct(counties$cases[amish_populated], counties$cases))
keep(s, "Amish-populated counties", sum(amish_populated))
keep(s, "Percent of residents in Amish-populated counties", pct(counties$population[amish_populated], counties$population))

# Cases left out (states not analyzed, or no county), as if all in counties without Amish
national <- sum(cases$cases[cases$date >= start])
keep(s, "Cases left out", national - sum(counties$cases))
keep(s, "Percent of all cases in Amish-populated counties, at least", pct(counties$cases[amish_populated], national))

# Five states with most cases
top <- sort(tapply(counties$cases, counties$state, sum), decreasing = TRUE)[1:5]
keep(s, paste("Cases,", names(top)), as.vector(top))

# Before May; all of 2026 against 2025, same counties
before <- counties$cases_2026 - counties$cases
keep(s, "Cases, 1 January to 30 April", sum(before))
keep(s, "Percent of these in Amish-populated counties", pct(before[amish_populated], before))
keep(s, "Cases, 2026", sum(counties$cases_2026))
keep(s, "Cases, 2025", sum(counties$cases_2025))
keep(s, "Cases, 2026 over 2025", sum(counties$cases_2026) / sum(counties$cases_2025))
keep(s, "Percent of 2026 cases in Amish-populated counties", pct(counties$cases_2026[amish_populated], counties$cases_2026))

# All tracker cases, every state, with a county or not
s <- "Introduction and Discussion"
all_rows <- c(sum(cases$cases[substr(cases$date, 1, 4) == "2026"]), sum(cases$cases[substr(cases$date, 1, 4) == "2025"]))
keep(s, c("Cases, 2026, all tracker rows", "Cases, 2025, all tracker rows", "Cases, 2026 over 2025, all tracker rows"),
     c(all_rows, all_rows[1] / all_rows[2]))

# Main model
s <- "Results: Case rates rose with the Amish portion of a county's population"
main <- nb("band")
keep_ratios(s, "Rate ratio", ratios(main, "band"))

s <- "Appendix section 3. Statistical models and checks"
keep(s, "Theta, main model", main$theta)
keep(s, "Counties with no cases, observed", sum(counties$cases == 0))
keep(s, "Counties with no cases, predicted", sum(dnbinom(0, mu = fitted(main), size = main$theta)))
share <- 100 * counties$amish / counties$population
keep(s, "Highest Amish share (%), Holmes County, Ohio", share[counties$fips == "39075"])
keep(s, "Second highest Amish share (%), LaGrange County, Indiana", share[counties$fips == "18087"])
keep(s, "Cases per 1,000 Amish adherents, Amish-populated counties", 1000 * sum(counties$cases[amish_populated]) / sum(counties$amish))

# Table S3; unadjusted model without state effects
unadjusted <- nb("band", state = FALSE)
by_band <- function(x, f = sum) as.vector(tapply(x, counties$band, f))
published <- !is.na(counties$coverage_2024_25)
r0 <- rbind(c(1, NA, NA), as.matrix(ratios(unadjusted, "band")[-1]))
r1 <- rbind(c(1, NA, NA), as.matrix(ratios(main, "band")[-1]))
s3 <- data.frame(band = band_labels, counties = as.vector(table(counties$band)), residents = by_band(counties$population),
                 amish = by_band(counties$amish), cases = by_band(counties$cases), counties_with_case = by_band(counties$reported),
                 cases_per_100000 = 1e5 * by_band(counties$cases) / by_band(counties$population),
                 unadjusted = r0[, 1], unadjusted_low = r0[, 2], unadjusted_high = r0[, 3],
                 adjusted = r1[, 1], adjusted_low = r1[, 2], adjusted_high = r1[, 3],
                 percent_nonmetro = 100 * by_band(counties$rural_urban >= 4, mean),
                 counties_with_coverage = by_band(published),
                 mean_coverage = by_band(counties$coverage_2024_25, function(x) mean(x, na.rm = TRUE)))
write.csv(s3, "output/table_s3.csv", row.names = FALSE)
s <- "Table S3. Counties analyzed, by Amish share of residents"
for (i in 1:5) {
  b <- band_labels[i]
  keep(s, paste0(c("Counties", "Residents", "Amish adherents", "Cases", "Counties with a case", "Cases per 100,000 residents"),
                 ", band ", b), unlist(s3[i, 2:7]))
  if (i > 1) {
    keep(s, paste("Unadjusted rate ratio, band", b), s3$unadjusted[i], s3$unadjusted_low[i], s3$unadjusted_high[i])
    keep(s, paste("Adjusted rate ratio, band", b), s3$adjusted[i], s3$adjusted_low[i], s3$adjusted_high[i])
  }
  keep(s, paste0(c("Percent nonmetropolitan", "Counties with published coverage", "Mean published coverage (%)"),
                 ", band ", b), unlist(s3[i, 14:16]))
}
keep(s, paste("All counties analyzed:", c("counties", "residents", "Amish adherents", "cases", "counties with a case",
                                          "counties with published coverage")),
     c(nrow(counties), colSums(s3[c("residents", "amish", "cases", "counties_with_case", "counties_with_coverage")])))

# Figure 1, county map
write.csv(data.frame(counties[c("fips", "county", "state", "population", "amish")], percent_amish = share,
                     band = counties$band, cases = counties$cases, cases_per_100000 = 1e5 * counties$cases / counties$population),
          "output/fig1_counties.csv", row.names = FALSE)

# Figure 2, cases per week (Sunday to Saturday), 1 January to 25 December
x <- subset(cases, date >= "2026-01-01" & fips %in% counties$fips)
weeks  <- seq(as.Date("2025-12-28"), end, by = 7)
x$week <- factor(format(weeks[as.integer(as.Date(x$date) - weeks[1]) %/% 7 + 1]), format(weeks))
x$amish <- factor(x$fips %in% counties$fips[amish_populated], c(TRUE, FALSE), c("amish_populated", "without_amish"))
fig2 <- as.data.frame.matrix(xtabs(cases ~ week + amish, x))
write.csv(data.frame(week_starting = rownames(fig2), fig2), "output/fig2_cases_by_week.csv", row.names = FALSE)

# Figure 3: residents and cases by band (A), rate ratios (B), mean published coverage (C)
write.csv(data.frame(band = band_labels, percent_residents = 100 * s3$residents / sum(s3$residents),
                     percent_cases = 100 * s3$cases / sum(s3$cases), s3[c("adjusted", "adjusted_low", "adjusted_high", "mean_coverage")]),
          "output/fig3_bands.csv", row.names = FALSE)

# Table S8, counties with 2,000 or more Amish adherents
s <- "Results: All but one county with 2,000 or more Amish have reported cases, albeit with a wide range"
large <- counties[counties$amish >= 2000, ]
large <- large[order(-large$amish), ]
keep(s, "Counties with 2,000 or more Amish adherents", nrow(large))
keep(s, "Of these, with cases", sum(large$cases > 0))
for (f in c("42071", "39075", "18087")) {
  x <- large[large$fips == f, ]
  keep(s, paste0(x$county, ", ", x$state, ": ", c("Amish adherents", "cases", "month of first case")),
       c(x$amish, x$cases, as.integer(substr(x$first_case, 6, 7))))
}
s8 <- data.frame(county = paste0(sub(" County$", "", large$county), ", ", large$state), amish = large$amish,
                 percent_amish = 100 * large$amish / large$population, cases = large$cases,
                 first_case = ifelse(large$reported == 1, large$first_case, "none"),
                 cases_per_1000_amish = 1000 * large$cases / large$amish)
write.csv(s8, "output/table_s8.csv", row.names = FALSE)
s <- "Table S8. The 30 counties with 2,000 or more Amish adherents"
for (i in seq_len(nrow(s8))) {
  keep(s, paste0(s8$county[i], ": ", c("Amish adherents", "Amish share of residents (%)", "cases", "cases per 1,000 Amish adherents")),
       unlist(s8[i, c(2:4, 6)]))
}
