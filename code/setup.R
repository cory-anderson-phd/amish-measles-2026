# Packages, dates, functions

suppressPackageStartupMessages({
  library(MASS)
  library(survival)
  library(sandwich)
})

start <- as.Date("2026-05-01")
end   <- as.Date("2026-12-25")   # Johns Hopkins tracker upload of 25 December 2026

traditions <- c("amish", "amish_mennonite", "old_order_mennonite", "conservative_mennonite",
                "german_baptist", "hutterite", "apostolic_christian", "holdeman_reformed",
                "bruderhof", "intentionalist")
closest   <- traditions[2:4]    # the three groups closest to the Amish
remaining <- traditions[5:10]

read <- function(file) read.csv(file, colClasses = c(fips = "character"), encoding = "UTF-8")

# Cases per county between two dates (inclusive), counties in file order
tally <- function(from, to, what = "cases", x = cases, fips = counties$fips) {
  x <- x[x$date >= from & x$date <= to & !is.na(x$fips), ]
  as.vector(xtabs(x[[what]] ~ factor(x$fips, fips)))
}

# Bands, adherents as percent of residents; a band includes its upper bound
band_labels <- c("none", "under 0.5%", "0.5 to 2%", "2 to 5%", "5% or more")
bands <- function(adherents, population, cutpoints = c(0.5, 2, 5), labels = band_labels) {
  cut(100 * adherents / population, c(-Inf, 0, cutpoints, Inf), labels = labels)
}

# Adherents per 1,000 residents, logged
per_1000 <- function(adherents, population) log1p(1000 * adherents / population)

# Negative binomial, state fixed effects, population offset
# Theta given a start; without one, glm.nb's Poisson start fails on these data
nb <- function(terms, data = counties, state = TRUE) {
  f <- as.formula(paste("cases ~", terms, if (state) "+ state", "+ offset(log(population))"))
  glm.nb(f, data, init.theta = 0.15, control = glm.control(maxit = 200))
}

# Ratios, Wald 95% CIs. The main pipeline multiplied standard errors by 1.96 in its checks of the main model and
# by qnorm(0.975) = 1.959964 in its coverage, predictor, Plain Anabaptist group and Cox models; z follows it,
# which matters only beyond the decimals reported
z95 <- qnorm(0.975)
ratios <- function(model, term, V = vcov(model), z = 1.96) {
  b  <- coef(model)[grep(term, names(coef(model)))]
  se <- sqrt(diag(V))[names(b)]
  data.frame(term = sub("^(band|other_cut|log_)", "", names(b)), value = exp(b), low = exp(b - z * se), high = exp(b + z * se))
}

# Likelihood ratio test, smaller vs. larger model
lr_test <- function(small, large) {
  stat <- 2 * as.numeric(logLik(large) - logLik(small))
  df   <- attr(logLik(large), "df") - attr(logLik(small), "df")
  c(stat = stat, p = pchisq(stat, df, lower.tail = FALSE))
}

# Results, one row per number
results <- data.frame()
keep <- function(section, result, value, low = NA, high = NA) {
  results <<- rbind(results, data.frame(section, result, value, low, high, row.names = NULL))
}
keep_ratios <- function(section, result, r) keep(section, paste0(result, ", ", r$term), r$value, r$low, r$high)

# The same rows again under another section, for numbers quoted in more than one place
also <- function(section, from, rows) {
  x <- results[results$section == from & results$result %in% rows, ]
  stopifnot(nrow(x) == length(rows))
  x$section <- section
  results <<- rbind(results, x)
}

pct <- function(x, y) 100 * sum(x) / sum(y)

dir.create("output", showWarnings = FALSE)
