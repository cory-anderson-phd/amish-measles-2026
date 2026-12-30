# Sensitivity analyses and further checks
# Appendix section 3 and table S5

s <- "Table S5. Sensitivity analyses and further checks"
main <- nb("band")
keep_ratios(s, "Main model", ratios(main, "band"))

# Specified in advance: cases in adjacent counties over the same window, including placed cases in states left out
window <- subset(cases, date >= start & date <= end & !is.na(fips))
total  <- tapply(window$cases, window$fips, sum)[neighbors$neighbor]
total[is.na(total)] <- 0
counties$neighbor_cases <- as.vector(xtabs(total ~ factor(neighbors$fips, counties$fips)))
near <- nb("band + log1p(neighbor_cases)")
r <- ratios(near, "band|neighbor")
r$term[5] <- "per log unit of 1 + cases"
keep_ratios(s, "Plus cases in adjacent counties", r)
keep(s, "Cases in adjacent counties in states not analyzed, counted once per analyzed county they border", sum(total[!neighbors$neighbor %in% counties$fips]))

# Specified in advance: rurality, nine categories (2023; Connecticut 2013)
keep_ratios(s, "Plus rural-urban continuum code", ratios(nb("band + factor(rural_urban)"), "band"))

# Specified in advance: cases from 1 January
whole <- counties
whole$cases <- counties$cases_2026
keep_ratios(s, "Cases from 1 January", ratios(nb("band", whole), "band"))

# Specified in advance: standard errors clustered by state
keep_ratios(s, "Standard errors clustered by state", ratios(main, "band", vcovCL(main, cluster = counties$state, type = "HC0")))

# Further checks: without Wisconsin; cases to 30 November
keep_ratios(s, "Without Wisconsin", ratios(nb("band", droplevels(subset(counties, state != "Wisconsin"))), "band", z = z95))
november <- counties
november$cases <- tally(start, "2026-11-30")
keep(s, "Cases, 1 May to 30 November", sum(november$cases))
keep_ratios(s, "Cases to 30 November", ratios(nb("band", november), "band", z = z95))

# Further check: Amish projected to 2026, one growth rate for all counties, non-Amish residents held at 2020
p <- read.csv("data/sources/amish_projection.csv")$amish        # 2020, 2025, 2030
growth <- p[2] * (p[3] / p[2])^(1 / 5) / p[1]                   # 2026, geometric between 2025 and 2030
later  <- counties
later$amish      <- counties$amish * growth
later$population <- counties$population + later$amish - counties$amish
later$band       <- bands(later$amish, later$population)
keep_ratios(s, "Amish adherents projected to 2026", ratios(nb("band", later), "band"))

# Further check: other cutpoints
share <- 100 * counties$amish / counties$population
cutpoints <- list("shifted down (0.25, 1, 4%)" = c(0.25, 1, 4), "shifted up (1, 3, 10%)" = c(1, 3, 10),
                  "at the quartiles" = quantile(share[share > 0], 1:3 / 4))
for (x in names(cutpoints)) {
  counties$other_cut <- bands(counties$amish, counties$population, cutpoints[[x]], paste("band", 0:4))
  keep(s, paste0("Cutpoints ", x, ", band ", 1:4), exp(coef(nb("other_cut"))[2:5]))   # point estimates, as in table S5
}

s <- "Appendix section 3. Statistical models and checks"
# Moran's I of Pearson residuals, row-standardized first-order adjacency, 999 permutations
i   <- match(neighbors$fips, counties$fips)
j   <- match(neighbors$neighbor, counties$fips)
i   <- i[!is.na(j)]; j <- j[!is.na(j)]
n   <- tabulate(i, nrow(counties))
has <- which(n > 0)
moran <- function(e) {
  z <- e - mean(e[has])
  sum(z[i] * z[j] / n[i]) / sum(z[has]^2)
}
shuffle <- function(e) { e[has] <- e[sample(has)]; e }
set.seed(1)
for (x in c("main model", "model with cases in adjacent counties")) {
  e <- residuals(if (x == "main model") main else near, type = "pearson")
  p_value <- (1 + sum(replicate(999, moran(shuffle(e))) >= moran(e))) / 1000
  keep(s, paste0(c("Moran's I, ", "P, Moran's I, "), x), c(moran(e), p_value))
}
keep(s, "Counties with an analyzed neighbor, in Moran's I", length(has))
keep(s, paste("Quartile of Amish share (%), counties with Amish,", 1:3), as.vector(cutpoints[[3]]))
keep(s, "Amish growth, 2020 to 2026, projected (%)", 100 * (growth - 1))
keep(s, "Counties in a higher band, projected", sum(later$band != counties$band))
keep(s, c("Counties, band 5% or more, 2020", "Counties, band 5% or more, projected"), c(sum(counties$band == "5% or more"), sum(later$band == "5% or more")))
keep(s, "Cases per 1,000 Amish adherents, Amish-populated counties, projected", 1000 * sum(counties$cases[counties$amish > 0]) / sum(later$amish))

also("Results: Case rates rose with the Amish portion of a county's population", "Table S5. Sensitivity analyses and further checks",
     c("Plus cases in adjacent counties, 5% or more", "Cases to 30 November, 5% or more"))
