# Other Plain Anabaptist groups
# Results, sixth section; appendix tables S2 and S7

group <- c(amish = "Amish", amish_mennonite = "Amish-Mennonite", old_order_mennonite = "Old Order Mennonite",
           conservative_mennonite = "Conservative Mennonite", german_baptist = "German Baptist", hutterite = "Hutterite",
           apostolic_christian = "Apostolic Christian", holdeman_reformed = "Holdeman and Reformed Mennonite",
           bruderhof = "Bruderhof", intentionalist = "Intentionalist")

s <- "Table S2. Plain Anabaptist groups in the counties analyzed"
keep(s, paste0(group, ": adherents"), colSums(counties[traditions]))
keep(s, paste0(group, ": counties with any"), colSums(counties[traditions] > 0))

closest_n   <- rowSums(counties[closest])
remaining_n <- rowSums(counties[remaining])
counties$closest_band   <- bands(closest_n, counties$population)
counties$remaining_band <- bands(remaining_n, counties$population)
for (x in traditions[-1]) counties[[paste0("log_", x)]] <- per_1000(counties[[x]], counties$population)

# The three closest groups as bands, added to the Amish bands; then the remaining groups
s <- "Table S7. Cases and other Plain Anabaptist groups"
amish_only   <- nb("band")
with_closest <- nb("band + closest_band")
keep(s, paste(c("LR statistic,", "P,"), "the three closest groups, as bands, added to the Amish bands"), lr_test(amish_only, with_closest))
no_pa <- droplevels(subset(counties, state != "Pennsylvania"))
keep(s, paste(c("LR statistic,", "P,"), "the same, Pennsylvania excluded"),
     lr_test(nb("band", no_pa), nb("band + closest_band", no_pa)))
keep(s, paste(c("LR statistic,", "P,"), "all remaining groups, as bands, added to the Amish and closest-group bands"),
     lr_test(with_closest, nb("band + closest_band + remaining_band")))

# The three closest groups, one at a time and together, as log(1 + adherents per 1,000 residents)
for (x in closest) {
  m <- nb(paste0("band + log_", x))
  keep_ratios(s, "Rate ratio, added alone to the Amish bands", transform(ratios(m, paste0("log_", x), z = z95), term = group[[x]]))
  keep(s, paste0(c("LR statistic, added alone to the Amish bands, ", "P, added alone to the Amish bands, "), group[[x]]), lr_test(amish_only, m))
}
together <- ratios(nb(paste0("band + ", paste0("log_", closest, collapse = " + "))), "log_", z = z95)
keep_ratios(s, "Rate ratio, with the other two closest groups", transform(together, term = group[term]))

# Remaining groups, one at a time, added to the Amish bands and to the Amish and closest-group bands
# The Bruderhof, in 13 counties, is too small and too geographically dispersed to estimate: its ratios run to zero (table S7, "not estimable")
for (x in remaining) {
  m <- nb(paste0("band + log_", x))
  keep(s, paste0(c("Rate ratio, added alone to the Amish bands, ", "P, added alone to the Amish bands, "), group[[x]]),
       c(exp(coef(m)[[paste0("log_", x)]]), lr_test(amish_only, m)[["p"]]))   # point estimate and P only, as in table S7
  m <- nb(paste0("band + closest_band + log_", x))
  keep_ratios(s, "Rate ratio, added alone to the Amish and closest-group bands", transform(ratios(m, paste0("log_", x), z = z95), term = group[[x]]))
  keep(s, paste0("P, added alone to the Amish and closest-group bands, ", group[[x]]), lr_test(with_closest, m)[["p"]])
}

# Amish-Mennonites, dropping one county at a time (counties with both adherents and cases)
dropped <- which(counties$amish_mennonite > 0 & counties$cases > 0)
stat <- sapply(dropped, function(i) lr_test(nb("band", counties[-i, ]), nb("band + log_amish_mennonite", counties[-i, ]))[["stat"]])
least <- counties[dropped[which.min(stat)], ]
keep(s, "Amish-Mennonite, counties dropped in turn", length(dropped))
keep(s, paste0(c("LR statistic, ", "P, "), "Amish-Mennonite, dropping the county that weakens it most (", least$county, ", ", least$state, ")"),
     c(min(stat), pchisq(min(stat), 1, lower.tail = FALSE)))

# Unadjusted cases per 1,000 adherents, in counties whose only Plain Anabaptists are the given group
per_1000_where <- function(label, members, i) {
  keep(s, paste0(c("Cases per 1,000 adherents, ", "Counties, "), label), c(1000 * sum(counties$cases[i]) / sum(members[i]), sum(i)))
}
per_1000_where("Amish, no other Plain Anabaptist group", counties$amish, counties$amish > 0 & closest_n == 0 & remaining_n == 0)
per_1000_where("the three closest groups, no Amish or remaining group", closest_n, counties$amish == 0 & closest_n > 0 & remaining_n == 0)
for (x in closest) {
  alone <- counties[[x]] > 0 & counties$amish == 0 & remaining_n == 0 & closest_n == counties[[x]]
  per_1000_where(paste0(group[[x]], ", no Amish, other closest or remaining group"), counties[[x]], alone)
}
for (x in remaining) {
  per_1000_where(paste0(group[[x]], ", no Amish or closest group"), counties[[x]], counties[[x]] > 0 & counties$amish + closest_n == 0)
}

also("Results: Cases were less associated with other Plain Anabaptists", s, c(
  "LR statistic, the three closest groups, as bands, added to the Amish bands", "P, the three closest groups, as bands, added to the Amish bands",
  "Cases per 1,000 adherents, Amish, no other Plain Anabaptist group",
  "Cases per 1,000 adherents, the three closest groups, no Amish or remaining group"))
