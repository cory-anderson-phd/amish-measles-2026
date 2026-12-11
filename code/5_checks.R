# Robustness checks
# Extended Data Table 2, Supplementary Table 1

s <- "Checks"
main <- nb("band")

# Neighbors' cases
window  <- subset(cases, date >= start & date <= end)
total   <- tapply(window$cases, window$fips, sum)[neighbors$neighbor]
total[is.na(total)] <- 0
counties$neighbor_cases <- as.vector(xtabs(total ~ factor(neighbors$fips, counties$fips)))
near <- nb("band + log1p(neighbor_cases)")
keep_ratios(s, "Rate ratio, neighbors' cases controlled", ratios(near, "band|neighbor"))
keep(s, "AIC, neighbors' cases controlled", AIC(near))

# Moran's I, row-standardized, 999 permutations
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
for (x in c("main model", "neighbors' cases controlled")) {
  e <- residuals(if (x == "main model") main else near, type = "pearson")
  p <- (1 + sum(replicate(999, moran(shuffle(e))) >= moran(e))) / 1000
  keep(s, paste0(c("Moran's I, ", "P, Moran's I, "), x), c(moran(e), p))
}
keep(s, "Counties in Moran's I", length(has))

# Standard errors clustered by state
keep_ratios(s, "Rate ratio, clustered", ratios(main, "band", vcovCL(main, cluster = counties$state, type = "HC0")))

# Rurality, nine categories
keep_ratios(s, "Rate ratio, rurality controlled", ratios(nb("band + factor(rural_urban)"), "band"))
metro <- counties$rural_urban <= 3
keep(s, "Percent nonmetropolitan, Amish-populated counties", 100 * mean(!metro[counties$amish > 0]))
keep(s, "Percent nonmetropolitan, counties without Amish", 100 * mean(!metro[counties$amish == 0]))

# Cases from 1 January
whole <- counties
whole$cases <- counties$cases_2026
keep_ratios(s, "Rate ratio, from 1 January", ratios(nb("band", whole), "band"))

# Other cutpoints
share <- 100 * counties$amish / counties$population
cutpoints <- list(down = c(0.25, 1, 4), up = c(1, 3, 10), quartiles = quantile(share[share > 0], 1:3 / 4))
for (x in names(cutpoints)) {
  counties$other_cut <- bands(counties$amish, counties$population, cutpoints[[x]], paste("band", 1:4))
  keep_ratios(s, paste("Rate ratio, cutpoints,", x), ratios(nb("other_cut"), "other_cut"))
}
keep(s, paste("Quartile", 1:3), as.vector(cutpoints$quartiles))

# Amish projected to 2026, one growth rate for all counties
p <- read.csv("data/sources/amish_projection.csv")$amish
growth <- p[2] * (p[3] / p[2])^(1 / 5) / p[1]
later  <- counties
later$amish      <- counties$amish * growth
later$population <- counties$population + later$amish - counties$amish
later$band       <- bands(later$amish, later$population)
keep(s, "Amish, North America, 2026", p[1] * growth)
keep(s, "Percent growth", 100 * (growth - 1))
keep(s, "Counties in a higher band", sum(later$band != counties$band))
keep(s, paste("Counties, projected, band", levels(later$band)), as.vector(table(later$band)))
keep_ratios(s, "Rate ratio, projected", ratios(nb("band", later), "band"))
keep(s, "Cases per 1,000 Amish, projected", 1000 * sum(counties$cases[counties$amish > 0]) / sum(later$amish))
