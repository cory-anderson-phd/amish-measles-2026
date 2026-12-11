# Published county vaccination coverage
# Fig. 3c, Extended Data Table 1

s <- "Coverage"
have <- droplevels(subset(counties, !is.na(coverage_2024_25)))
keep(s, "Counties with coverage", nrow(have))
keep(s, "Cases in these", sum(have$cases))
keep(s, "Percent of Amish in these", pct(have$amish, counties$amish))
keep(s, paste("Counties, band", levels(have$band)), as.vector(table(have$band)))
keep(s, paste("Mean coverage, band", levels(have$band)), as.vector(tapply(have$coverage_2024_25, have$band, mean)))

# Amish share alone, coverage alone, both; per 5 points lower coverage
have$lower <- -have$coverage_2024_25 / 5
amish_only    <- nb("band", have)
coverage_only <- nb("lower", have)
both          <- nb("band + lower", have)
keep_ratios(s, "Rate ratio, no coverage", ratios(amish_only, "band"))
keep_ratios(s, "Rate ratio, coverage controlled", ratios(both, "band"))
keep_ratios(s, "Rate ratio, 5 points lower coverage", ratios(both, "lower"))
keep_ratios(s, "Rate ratio, 5 points lower coverage, no Amish", ratios(coverage_only, "lower"))
keep(s, "AIC, coverage only less both", AIC(coverage_only) - AIC(both))

# 2025-26 coverage where published
newer <- !is.na(have$coverage_2025_26)
have$lower[newer] <- -have$coverage_2025_26[newer] / 5
both <- nb("band + lower", have)
keep(s, "Counties with 2025-26 coverage", sum(newer))
keep_ratios(s, "Rate ratio, 2025-26 coverage controlled", ratios(both, "band"))
keep_ratios(s, "Rate ratio, 5 points lower 2025-26 coverage", ratios(both, "lower"))

# Seneca County, New York
seneca <- subset(counties, fips == "36099")
keep(s, c("Coverage, Seneca County", "Cases, Seneca County"), c(seneca$coverage_2024_25, seneca$cases))
