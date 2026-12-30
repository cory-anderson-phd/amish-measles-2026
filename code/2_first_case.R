# Days to first case
# Results, third section; figure 4; appendix table S5, time to first case

s <- "Results: Measles cases reached Amish-populated counties sooner"
counties$amish_populated <- counties$amish > 0
for (x in c(TRUE, FALSE)) {
  i <- counties$amish_populated == x
  label <- if (x) "Amish-populated counties" else "counties without Amish"
  keep(s, paste0(c("Counties, ", "Reported a case, ", "Percent reported a case, "), label),
       c(sum(i), sum(counties$reported[i]), 100 * mean(counties$reported[i])))
}

# Figure 4: cumulative percent of counties reporting a first case, by band and day since 1 May
fig4 <- expand.grid(day = 0:as.integer(end - start), band = band_labels)
fig4$date <- start + fig4$day
fig4$counties <- as.vector(table(counties$band)[fig4$band])
fig4$reported <- mapply(function(d, b) sum(counties$reported == 1 & counties$days <= d & counties$band == b), fig4$day, fig4$band)
fig4$percent  <- 100 * fig4$reported / fig4$counties
write.csv(fig4[c("band", "day", "date", "counties", "reported", "percent")], "output/fig4_first_case.csv", row.names = FALSE)

# Days an adjacent county (any state) had reported a case in the prior 14
day <- as.integer(as.Date(cases$date) - start)
reports <- !is.na(cases$fips) & cases$cases > 0
adjacent_days <- lapply(counties$fips, function(f) {
  d <- day[reports & cases$fips %in% neighbors$neighbor[neighbors$fips == f]]
  unique(as.vector(outer(d, 1:14, "+")))
})

# One row per county per day, 1 May to first case or 25 December
county_days <- do.call(rbind, lapply(seq_len(nrow(counties)), function(i) {
  x <- counties[i, ]
  t <- 0:x$days
  data.frame(start = t, stop = t + 1, event = t == x$days & x$reported == 1, adjacent = t %in% adjacent_days[[i]],
             amish_populated = x$amish_populated, population = x$population, state = x$state)
}))

# Cox models, stratified by state (main text) and, as specified in advance, without state
models <- list(
  "stratified by state" = coxph(Surv(days + 1, reported) ~ amish_populated + log(population) + strata(state), counties),
  "stratified by state, with the neighbor indicator" =
    coxph(Surv(start, stop, event) ~ amish_populated + log(population) + adjacent + strata(state), county_days),
  "as specified in advance, without state" = coxph(Surv(days + 1, reported) ~ amish_populated + log(population), counties),
  "as specified in advance, with the neighbor indicator" =
    coxph(Surv(start, stop, event) ~ amish_populated + log(population) + adjacent, county_days))
hazard <- lapply(models, function(m) {
  r <- ratios(m, "amish_populated|adjacent", z = z95)
  r$term <- c(amish_populatedTRUE = "any Amish adherents", adjacentTRUE = "adjacent county reported a case in the previous 14 days")[r$term]
  r
})
for (x in names(hazard)[1:2]) keep_ratios(s, paste0("Hazard ratio, ", x), hazard[[x]])

s <- "Table S5. Sensitivity analyses and further checks: time to a county's first case"
for (x in names(hazard)) keep_ratios(s, paste0("Hazard ratio, ", x), hazard[[x]])
keep(s, "Counties reporting a case", sum(counties$reported))
keep(s, "County-days, counting-process data", nrow(county_days))
