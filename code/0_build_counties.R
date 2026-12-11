# County file, from public sources

sources <- "data/sources/"
counties <- read(paste0(sources, "population_2020.csv"))

# Measles cases, Johns Hopkins tracker
tracker <- read.csv(paste0(sources, "measles_tracker.csv"), colClasses = "character", fileEncoding = "UTF-8-BOM")
place   <- sub(", [^,]*$", "", tracker$location_name)
fips    <- sprintf("%05d", as.integer(tracker$location_id))

# No county: no code, or a region rather than a county name
no_county <- !fips %in% counties$fips |
  grepl("Unknown|HHS District|Metro|Region", place) |
  place %in% c("Central", "Eastern", "Northern", "Southern", "Western")

cases <- data.frame(date  = tracker$date,
                    state = sub("^.*, ", "", tracker$location_name),
                    fips  = ifelse(no_county, NA, fips),
                    cases = as.integer(tracker$value))
cases <- cases[cases$date <= end, ]
write.csv(cases, "data/cases.csv", row.names = FALSE, na = "")

# Left out: states with a quarter or more of 2026 cases lacking a county
year     <- subset(cases, date >= "2026-01-01")
lacking  <- tapply(year$cases * is.na(year$fips), year$state, sum) / tapply(year$cases, year$state, sum)
left_out <- names(lacking)[lacking >= 0.25]
counties <- counties[!counties$state %in% left_out, ]

# Cases per county
count <- function(from, to) {
  x <- subset(cases, date >= from & date <= to & !is.na(fips))
  as.integer(xtabs(cases ~ factor(fips, counties$fips), x))
}
counties$cases      <- count(start, end)
counties$cases_2026 <- count("2026-01-01", end)
counties$cases_2025 <- count("2025-01-01", "2025-12-31")

# Days from 1 May to first case; no case, full period
since_may <- subset(cases, date >= start & !is.na(fips))
first     <- tapply(since_may$date, since_may$fips, min)
counties$first_case <- as.vector(first[counties$fips])
counties$reported   <- as.integer(!is.na(counties$first_case))
counties$days       <- as.integer(ifelse(is.na(counties$first_case), end, as.Date(counties$first_case)) - as.numeric(start))

# Plain Anabaptist adherents, 2020 US Religion Census
# Blank: congregations counted, not adherents
adherents <- read(paste0(sources, "plain_anabaptist_adherents_2020.csv"))
adherents$adherents[is.na(adherents$adherents)] <- 0
groups    <- read.csv(paste0(sources, "plain_anabaptist_groups.csv"))
adherents$tradition <- groups$tradition[match(adherents$group_code, groups$group_code)]
for (x in traditions) {
  counties[[x]] <- as.integer(xtabs(adherents ~ factor(fips, counties$fips), adherents[adherents$tradition == x, ]))
}

# Vaccination coverage (%)
for (x in c("coverage_2024_25", "coverage_2025_26")) {
  coverage <- read(paste0(sources, x, ".csv"))
  counties[[x]] <- coverage$coverage[match(counties$fips, coverage$fips)]
}

# Rural-urban codes; Connecticut's from 2013, the last with its counties
codes <- read(paste0(sources, "rural_urban_codes.csv"))
counties$rural_urban <- codes$code[match(counties$fips, codes$fips)]

write.csv(counties, "data/counties.csv", row.names = FALSE, na = "")

# Neighboring counties, first-order; states left out included as neighbors
lines <- strsplit(readLines(paste0(sources, "county_adjacency.txt"), warn = FALSE), "\t", useBytes = TRUE)
from  <- sapply(lines, function(x) x[2])
from  <- from[nzchar(from)][cumsum(nzchar(from))]
pairs <- data.frame(fips = from, neighbor = sapply(lines, function(x) x[4]))

# Codes changed, 2010 to 2020; Valdez-Cordova, Alaska, split in two
recode <- c("46113" = "46102", "02270" = "02158", "51515" = "51019")
pairs[] <- lapply(pairs, function(x) ifelse(x %in% names(recode), recode[x], x))
old   <- pairs$fips == "02261" | pairs$neighbor == "02261"
split <- lapply(c("02063", "02066"), function(new) { x <- pairs[old, ]; x[x == "02261"] <- new; x })
pairs <- rbind(pairs[!old, ], do.call(rbind, split), c("02063", "02066"), c("02066", "02063"))

pairs <- unique(pairs[pairs$fips != pairs$neighbor & pairs$fips %in% counties$fips, ])
write.csv(pairs, "data/neighbors.csv", row.names = FALSE)

# Totals, with states left out
s <- "Data"
keep(s, "States left out", length(left_out))
in_out <- adherents$state %in% left_out
am     <- adherents$tradition == "amish"
n      <- adherents$adherents
keep(s, "Plain Anabaptist adherents, US", sum(n))
keep(s, "Plain Anabaptist groups", nrow(groups))
keep(s, "Amish adherents, US", sum(n[am]))
keep(s, "Amish, percent of Plain Anabaptists", pct(n[am], n))
keep(s, "Percent of Amish in states left out", pct(n[am & in_out], n[am]))
keep(s, "Percent of Plain Anabaptists in states left out", pct(n[in_out], n))
for (x in left_out) keep(s, paste("Percent of Amish in", x), pct(n[am & adherents$state == x], n[am]))
keep(s, "Counties analyzed", nrow(counties))
keep(s, "States analyzed, with Washington, D.C.", length(unique(counties$state)))
keep(s, "Residents analyzed", sum(counties$population))
