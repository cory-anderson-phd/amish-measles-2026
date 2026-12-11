# Case rates by Amish share of residents
# Figs. 1-3, Extended Data Tables 1 and 4

amish_populated <- counties$amish > 0

# Cases, residents in Amish-populated counties
s <- "Cases"
keep(s, "Cases, 1 May to 4 December", sum(counties$cases))
keep(s, "Amish-populated counties", sum(amish_populated))
keep(s, "Percent of cases in Amish-populated counties", pct(counties$cases[amish_populated], counties$cases))
keep(s, "Percent of residents in Amish-populated counties", pct(counties$population[amish_populated], counties$population))

# Cases left out, as if all in counties without Amish
national <- sum(cases$cases[cases$date >= start])
keep(s, "Cases left out", national - sum(counties$cases))
keep(s, "Percent of cases in Amish-populated counties, at least", pct(counties$cases[amish_populated], national))

# Five states with most cases
top <- sort(tapply(counties$cases, counties$state, sum), decreasing = TRUE)[1:5]
keep(s, paste("Cases,", names(top)), as.vector(top))

# Before May, national
early <- subset(cases, date >= "2026-01-01" & date < start)
keep(s, "Cases before May, national", sum(early$cases))
top <- sort(tapply(early$cases, early$state, sum), decreasing = TRUE)[1:3]
keep(s, paste("Cases before May,", names(top)), as.vector(top))

# Before May, counties analyzed
before <- counties$cases_2026 - counties$cases
keep(s, "Percent of cases before May in Amish-populated counties", pct(before[amish_populated], before))

# All of 2026, vs. 2025
keep(s, "Cases, 2026", sum(counties$cases_2026))
keep(s, "Cases, 2026 over 2025", sum(counties$cases_2026) / sum(counties$cases_2025))
keep(s, "Percent of 2026 cases in Amish-populated counties", pct(counties$cases_2026[amish_populated], counties$cases_2026))

# Main model
s <- "Main model"
main <- nb("band")
keep(s, paste("Counties, band", levels(counties$band)), as.vector(table(counties$band)))
keep_ratios(s, "Rate ratio", ratios(main, "band"))
keep(s, "AIC", AIC(main))
keep(s, "Theta", main$theta)
keep(s, "Counties with no cases, observed", sum(counties$cases == 0))
keep(s, "Counties with no cases, predicted", sum(dnbinom(0, mu = fitted(main), size = main$theta)))

# Fig. 2, cases per week
week <- as.Date("2025-12-28") + 7 * (as.integer(as.Date(cases$date) - as.Date("2025-12-28")) %/% 7)
fig2 <- subset(data.frame(week, cases), date >= "2026-01-01" & fips %in% counties$fips)
fig2$amish <- ifelse(fig2$fips %in% counties$fips[amish_populated], "amish_populated", "other")
write.csv(xtabs(cases ~ week + amish, fig2) |> as.data.frame.matrix(), "output/fig2_cases_by_week.csv")

# Fig. 3a, residents and cases by band
write.csv(data.frame(band = levels(counties$band),
                     percent_residents = 100 * prop.table(tapply(counties$population, counties$band, sum)),
                     percent_cases = 100 * prop.table(tapply(counties$cases, counties$band, sum))),
          "output/fig3a_residents_and_cases.csv", row.names = FALSE)

# Cases per 1,000 Amish adherents; 2014 Ohio outbreak for comparison
s <- "Large Amish counties"
ohio_2014 <- 1000 * 383 / 32630
rate <- 1000 * counties$cases / counties$amish
keep(s, "Cases per 1,000 Amish, all Amish-populated counties", 1000 * sum(counties$cases[amish_populated]) / sum(counties$amish))
keep(s, "Cases per 1,000, Ohio 2014", ohio_2014)
thousand <- counties$amish >= 1000 & counties$cases > 0
keep(s, "Counties, 1,000 or more Amish, with cases", sum(thousand))
keep(s, "Of these, above Ohio 2014", sum(rate[thousand] > ohio_2014))
keep(s, "Counties, 2,000 or more Amish", sum(counties$amish >= 2000))
keep(s, "Of these, with cases", sum(counties$amish >= 2000 & counties$cases > 0))

# Extended Data Table 4
large <- counties[counties$amish >= 2000, ]
large <- large[order(-large$amish), ]
write.csv(data.frame(large[c("county", "state", "amish")],
                     percent_amish = round(100 * large$amish / large$population, 1),
                     large[c("cases", "first_case")],
                     cases_per_1000_amish = round(1000 * large$cases / large$amish, 1)),
          "output/extended_data_table_4.csv", row.names = FALSE, na = "none")
