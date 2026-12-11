# Other Plain Anabaptist traditions
# Fig. 5, Extended Data Tables 3 and 6

s <- "Traditions"
keep(s, paste("Adherents,", traditions), colSums(counties[traditions]))
keep(s, paste("Counties with,", traditions), colSums(counties[traditions] > 0))

menno <- rowSums(counties[plain_mennonite])
other <- rowSums(counties[remaining])
counties$menno_band <- bands(menno, counties$population)
counties$other_band <- bands(other, counties$population)
for (x in traditions[-1]) counties[[paste0("log_", x)]] <- per_1000(counties[[x]], counties$population)

# Plain Mennonite bands added, then remaining groups
amish_only <- nb("band")
with_menno <- nb("band + menno_band")
with_other <- nb("band + menno_band + other_band")
keep(s, paste(c("LR statistic,", "P,"), "Plain Mennonite added"), lr_test(amish_only, with_menno))
keep(s, paste(c("LR statistic,", "P,"), "remaining groups added"), lr_test(with_menno, with_other))

# Same, without Pennsylvania
no_pa <- droplevels(subset(counties, state != "Pennsylvania"))
keep(s, paste(c("LR statistic,", "P,"), "Plain Mennonite added, no Pennsylvania"),
     lr_test(nb("band", no_pa), nb("band + menno_band", no_pa)))

# Plain Mennonite traditions, one at a time
for (x in plain_mennonite) {
  m <- nb(paste0("band + log_", x))
  keep_ratios(s, "Rate ratio, alone", ratios(m, paste0("log_", x)))
  keep(s, paste(c("LR statistic, alone,", "P, alone,"), x), lr_test(amish_only, m))
}

# All three together
together <- nb(paste0("band + ", paste0("log_", plain_mennonite, collapse = " + ")))
keep_ratios(s, "Rate ratio, together", ratios(together, "log_"))

# Remaining traditions, one at a time
for (x in remaining) {
  m <- nb(paste0("band + log_", x))
  keep_ratios(s, "Rate ratio, added to Amish", ratios(m, paste0("log_", x)))
  keep(s, paste("P, added to Amish,", x), lr_test(amish_only, m)["p"])
  m <- nb(paste0("band + menno_band + log_", x))
  keep_ratios(s, "Rate ratio, added to Amish and Plain Mennonite", ratios(m, paste0("log_", x)))
  keep(s, paste("P, added to Amish and Plain Mennonite,", x), lr_test(with_menno, m)["p"])
}

# Amish-Mennonites, dropping one county at a time
drop <- which(counties$amish_mennonite > 0 & counties$cases > 0)
stat <- sapply(drop, function(i) lr_test(nb("band", counties[-i, ]), nb("band + log_amish_mennonite", counties[-i, ]))["stat"])
least <- counties[drop[which.min(stat)], ]
keep(s, "Amish-Mennonite counties dropped in turn", length(drop))
keep(s, paste0("Lowest LR statistic, ", least$county, ", ", least$state, " dropped"), min(stat))

# Unadjusted cases per 1,000 adherents, counties with only that tradition
unadjusted <- function(label, members, i) {
  keep(s, paste("Cases per 1,000,", label), 1000 * sum(counties$cases[i]) / sum(members[i]))
  keep(s, paste("Cases,", label), sum(counties$cases[i]))
  keep(s, paste("Counties,", label), sum(i))
}
unadjusted("only Amish", counties$amish, counties$amish > 0 & menno == 0 & other == 0)
unadjusted("only Plain Mennonite", menno, counties$amish == 0 & menno > 0 & other == 0)
unadjusted("only remaining groups", other, counties$amish == 0 & menno == 0 & other > 0)
for (x in plain_mennonite) {
  unadjusted(paste("only", x), counties[[x]], counties[[x]] > 0 & rowSums(counties[traditions]) == counties[[x]])
}
for (x in remaining) {
  unadjusted(paste(x, "without Amish or Plain Mennonite"), counties[[x]], counties[[x]] > 0 & counties$amish + menno == 0)
}
keep(s, "Cases, counties with Hutterites", sum(counties$cases[counties$hutterite > 0]))

# Overlap with Amish
near <- counties$amish > 0
keep(s, "Percent of Amish- and Conservative Mennonites in Amish-populated counties",
     pct(rowSums(counties[near, plain_mennonite[-2]]), rowSums(counties[plain_mennonite[-2]])))
keep(s, "Percent of Old Order Mennonites in Amish-populated counties",
     pct(counties$old_order_mennonite[near], counties$old_order_mennonite))
