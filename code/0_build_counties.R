# County file, from public sources
# Appendix section 2 and table S1

sources <- "data/sources/"
counties <- read(paste0(sources, "population_2020.csv"))   # all 3,143 counties, FIPS order

# Measles cases, Johns Hopkins tracker: reported cases by county and day
tracker <- read.csv(paste0(sources, "measles_tracker.csv"), colClasses = "character", fileEncoding = "UTF-8-BOM")
place   <- sub(", [^,]*$", "", tracker$location_name)
fips    <- sprintf("%05d", as.integer(tracker$location_id))

# No county: no county code, or a region rather than a county name
no_county <- !fips %in% counties$fips |
  grepl("Unknown|HHS District|Metro|Region", place) |
  place %in% c("Central", "Eastern", "Northern", "Southern", "Western")

# Known imported cases, from the tracker's file by case type; every such row matches a row of reported cases
detailed <- read.csv(paste0(sources, "measles_tracker_detailed.csv"), colClasses = "character", fileEncoding = "UTF-8-BOM")
detailed <- detailed[detailed$outcome_type == "case_imported", ]
row_key  <- function(x) paste(x$location_name, x$location_id, x$date)
imported <- as.integer(detailed$value)[match(row_key(tracker), row_key(detailed))]

cases <- data.frame(date     = tracker$date,
                    state    = sub("^.*, ", "", tracker$location_name),
                    fips     = ifelse(no_county, NA, fips),
                    cases    = as.integer(tracker$value),
                    imported = ifelse(is.na(imported), 0L, imported))
cases <- cases[cases$date <= end, ]
write.csv(cases, "data/cases.csv", row.names = FALSE, na = "")

# Left out: states with a quarter or more of 2026 cases lacking a county
year     <- subset(cases, date >= "2026-01-01")
placed   <- tapply(year$cases * !is.na(year$fips), year$state, sum)
unplaced <- tapply(year$cases * is.na(year$fips), year$state, sum)
lacking  <- unplaced / (placed + unplaced)
left_out <- names(lacking)[lacking >= 0.25]
all_counties <- counties
counties <- counties[!counties$state %in% left_out, ]

# Cases per county
counties$cases      <- tally(start, end)
counties$cases_2026 <- tally("2026-01-01", end)
counties$cases_2025 <- tally("2025-01-01", "2025-12-31")

# Days from 1 May to first case; no case, the full period
since_may <- subset(cases, date >= start & !is.na(fips))
first     <- tapply(since_may$date, since_may$fips, min)
counties$first_case <- as.vector(first[counties$fips])
counties$reported   <- as.integer(!is.na(counties$first_case))
counties$days       <- as.integer(as.Date(ifelse(counties$reported == 1, counties$first_case, format(end))) - start)

# Plain Anabaptist adherents, 2020 U.S. Religion Census
# Blank: congregations counted, not adherents
adherents <- read(paste0(sources, "plain_anabaptist_adherents_2020.csv"))
adherents$adherents[is.na(adherents$adherents)] <- 0
groups    <- read.csv(paste0(sources, "plain_anabaptist_groups.csv"), colClasses = "character")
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

# Methods and appendix section 2: the counties analyzed and those left out
s <- "Methods: Measles cases"
am <- adherents$tradition == "amish"
n  <- adherents$adherents
keep(s, "States left out, a quarter or more of 2026 cases without a county", length(left_out))
keep(s, "Counties analyzed", nrow(counties))
keep(s, "States analyzed, besides Washington, D.C.", length(setdiff(counties$state, "District of Columbia")))
keep(s, "Residents analyzed (2020)", sum(counties$population))
keep(s, "Amish adherents in the states left out", sum(n[am & adherents$state %in% left_out]))
keep(s, "Percent of U.S. Amish adherents in the states left out", pct(n[am & adherents$state %in% left_out], n[am]))
keep(s, "Percent of U.S. Amish adherents in the states analyzed", 100 - pct(n[am & adherents$state %in% left_out], n[am]))

s <- "Appendix section 2. Measles cases"
keep(s, "Counties in the states left out", sum(all_counties$state %in% left_out))
keep(s, "Residents in the states left out (2020)", sum(all_counties$population[all_counties$state %in% left_out]))
analyzed_2026 <- year[year$state %in% counties$state, ]
keep(s, "2026 cases without a county in the states analyzed", sum(analyzed_2026$cases[is.na(analyzed_2026$fips)]))
pa <- subset(cases, state == "Pennsylvania" & date >= "2026-01-01" & date < start)
keep(s, "Pennsylvania cases, 1 January to 30 April", sum(pa$cases))
keep(s, "Pennsylvania cases, February", sum(pa$cases[substr(pa$date, 6, 7) == "02"]))
keep(s, "Pennsylvania's first case since 1 May, day of May", as.integer(substr(min(cases$date[cases$state == "Pennsylvania" & cases$date >= start]), 9, 10)))

s <- "Methods: Amish and other Plain Anabaptist populations"
keep(s, "Plain Anabaptist groups", nrow(groups))
keep(s, "Plain Anabaptist adherents, US", sum(n))
keep(s, "Amish adherents, US", sum(n[am]))
keep(s, "Amish, percent of Plain Anabaptists", pct(n[am], n))

# Table S1
amish_by_state <- tapply(n[am], adherents$state[am], sum)
s1 <- data.frame(state = left_out, cases_with_county = placed[left_out], cases_without_county = unplaced[left_out],
                 percent_without = 100 * lacking[left_out], amish = amish_by_state[left_out], row.names = NULL)
s1$amish[is.na(s1$amish)] <- 0
s1$percent_of_us_amish <- 100 * s1$amish / sum(n[am])
s1 <- s1[order(-s1$amish, s1$state), ]
write.csv(s1, "output/table_s1.csv", row.names = FALSE)
s <- "Table S1. Cases placed in a county, by state: states not analyzed"
for (i in seq_len(nrow(s1))) {
  keep(s, paste0(s1$state[i], ": ", c("2026 cases with a county", "2026 cases without a county", "percent without a county",
                                      "Amish adherents", "percent of U.S. Amish adherents")), unlist(s1[i, -1]))
}
