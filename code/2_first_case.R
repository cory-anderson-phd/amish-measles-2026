# Days to first case
# Fig. 4, Extended Data Table 2

s <- "First case"
counties$amish_populated <- counties$amish > 0
for (x in c(TRUE, FALSE)) {
  i <- counties$amish_populated == x
  label <- if (x) "Amish-populated counties" else "counties without Amish"
  keep(s, paste("Reported a case,", label), sum(counties$reported[i]))
  keep(s, paste("Percent reported a case,", label), 100 * mean(counties$reported[i]))
}

# Fig. 4
fig4 <- subset(counties, reported == 1, c(fips, band, days))
write.csv(fig4[order(fig4$band, fig4$days), ], "output/fig4_days_to_first_case.csv", row.names = FALSE)

# Cox model, by state
cox <- coxph(Surv(days + 1, reported) ~ amish_populated + log(population) + strata(state), counties)
keep_ratios(s, "Hazard ratio, by state", ratios(cox, "amish_populated"))

# Days an adjacent county had reported in prior 14
day <- as.integer(as.Date(cases$date) - start)
adjacent_days <- lapply(counties$fips, function(f) {
  reports <- day[cases$fips %in% neighbors$neighbor[neighbors$fips == f]]
  unique(as.vector(outer(reports, 1:14, "+")))
})

# One row per county per day
county_days <- do.call(rbind, lapply(seq_len(nrow(counties)), function(i) {
  x <- counties[i, ]
  t <- 0:x$days
  data.frame(start = t, stop = t + 1, event = t == x$days & x$reported == 1,
             adjacent = t %in% adjacent_days[[i]],
             amish_populated = x$amish_populated, population = x$population, state = x$state)
}))

# Adjacent reports controlled, by state
cox <- coxph(Surv(start, stop, event) ~ amish_populated + log(population) + adjacent + strata(state), county_days)
keep_ratios(s, "Hazard ratio, adjacent controlled, by state", ratios(cox, "amish_populated|adjacent"))

# As specified in advance, without state
cox <- coxph(Surv(days + 1, reported) ~ amish_populated + log(population), counties)
keep_ratios(s, "Hazard ratio, no state", ratios(cox, "amish_populated"))
cox <- coxph(Surv(start, stop, event) ~ amish_populated + log(population) + adjacent, county_days)
keep_ratios(s, "Hazard ratio, adjacent controlled, no state", ratios(cox, "amish_populated|adjacent"))
