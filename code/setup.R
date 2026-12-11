# Packages, dates, functions

suppressPackageStartupMessages({
  library(MASS)
  library(survival)
  library(sandwich)
})

start <- as.Date("2026-05-01")
end   <- as.Date("2026-12-04")

traditions <- c("amish", "amish_mennonite", "old_order_mennonite", "conservative_mennonite",
                "german_baptist", "hutterite", "apostolic_christian", "holdeman_reformed",
                "bruderhof", "intentionalist")
plain_mennonite <- traditions[2:4]
remaining       <- traditions[5:10]

read <- function(file) read.csv(file, colClasses = c(fips = "character"), encoding = "UTF-8")

# Bands, adherents as percent of residents
bands <- function(adherents, population, cutpoints = c(0.5, 2, 5),
                  labels = c("under 0.5%", "0.5-2%", "2-5%", "5% or more")) {
  cut(100 * adherents / population, c(-Inf, 0, cutpoints, Inf), labels = c("none", labels))
}

# Adherents per 1,000 residents, logged
per_1000 <- function(adherents, population) log1p(1000 * adherents / population)

# Negative binomial, state fixed effects, population offset
# Theta given a start; glm.nb fails without
nb <- function(terms, data = counties) {
  f <- as.formula(paste("cases ~", terms, "+ state + offset(log(population))"))
  glm.nb(f, data, init.theta = 0.15, control = glm.control(maxit = 200))
}

# Ratios, 95% CIs
ratios <- function(model, term, V = vcov(model)) {
  b  <- coef(model)[grep(term, names(coef(model)))]
  se <- sqrt(diag(V))[names(b)]
  data.frame(term = sub("^(band|other_cut|log_)", "", names(b)), value = exp(b),
             low = exp(b - qnorm(0.975) * se), high = exp(b + qnorm(0.975) * se))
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

pct <- function(x, y) 100 * sum(x) / sum(y)
