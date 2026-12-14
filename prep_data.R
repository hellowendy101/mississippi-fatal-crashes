# prep_data.R
# Run this once. It reads the raw FARS files (too big for GitHub),
# cleans and summarises them, and saves small files in data/ for index.qmd.

library(dplyr)
library(readxl)

dir.create("data", showWarnings = FALSE)

# ---- 1. Load the raw FARS accident files (one row = one fatal crash) ----

# Some files start with a hidden character that turns "STATE" into "ï..STATE".
# fix_names() removes it from the start of every column name.
fix_names <- function(df) {
  names(df) <- sub("^ï\\.\\.", "", names(df))
  df
}

read_acc <- function(year) {
  read.csv(paste0("data-raw/", year, "accident.csv"), fileEncoding = "latin1") %>%
    fix_names() %>%
    mutate(year = year)
}

acc <- bind_rows(lapply(2020:2024, read_acc)) %>%
  select(year, STATE, STATENAME, ST_CASE, HOUR, LATITUDE, LONGITUD, TWAY_ID)


# ---- 2. Figure 1: fatal crashes per 100,000 residents by state, 2024 ----

# 2024 Census population by state (same file and cleaning as Exercise 1)
pop <- read_excel("data-raw/2024Population.xlsx", range = "A10:G60", col_names = FALSE) %>%
  select(...1, ...7) %>%
  rename(STATENAME = ...1, pop_2024 = ...7) %>%
  mutate(STATENAME = sub("^\\.", "", STATENAME))   # Census writes ".Alabama"

state_rates <- acc %>%
  filter(year == 2024) %>%
  count(STATENAME, name = "fatal_crashes") %>%
  left_join(pop, by = "STATENAME") %>%
  mutate(rate = fatal_crashes / pop_2024 * 100000,   # per 100,000 residents
         state = ifelse(STATENAME == "District of Columbia", "DC",
                        state.abb[match(STATENAME, state.name)]))

# Check: every state should have a population (0 missing), and Mississippi on top
print(sum(is.na(state_rates$pop_2024)))
print(head(arrange(state_rates, desc(rate)), 3))

write.csv(state_rates, "data/state_rates_2024.csv", row.names = FALSE)


# ---- 3. Figure 2: share of each year's fatal crashes by hour, U.S. ----

# HOUR = 99 means unknown (FARS manual); report how many, then leave them out
pct_unknown_hour <- mean(acc$HOUR == 99)
print(pct_unknown_hour)

hour_share <- acc %>%
  filter(HOUR != 99) %>%
  count(year, HOUR) %>%
  group_by(year) %>%
  mutate(share = n / sum(n)) %>%      # hour's crashes / that year's total
  ungroup()

write.csv(hour_share, "data/hour_share.csv", row.names = FALSE)

# ---- 8. Highway lines for the interactive map (for drawing only, not for lengths) ----

library(sf)
library(tigris)
options(tigris_use_cache = TRUE)   # keep the download, so it only happens once

# Census TIGER primary and secondary roads for Mississippi
ms_roads <- primary_secondary_roads(state = "MS", year = 2023) %>%
  mutate(
    # The two coastal highways get the highlight. TIGER writes US-90 two ways.
    highlight = grepl("^I- 10$|^(US Hwy|Hwy) 90$", FULLNAME)
  ) %>%
  # Keep interstates (I) and U.S. routes (U) only; state routes would clutter the map
  filter(RTTYP %in% c("I", "U") | highlight) %>%
  st_transform(3814) %>%                       # same Mississippi projection as the map
  st_simplify(dTolerance = 100) %>%            # fewer points (100 m), so the file is small
  group_by(highlight) %>%
  summarise(geometry = st_union(geometry), .groups = "drop")   # one shape per color

# Check: should be 2 rows (gray roads and red roads). Red lines should run along the coast.
print(ms_roads)
plot(st_geometry(ms_roads), col = ifelse(ms_roads$highlight, "red", "gray"))

saveRDS(ms_roads, "data/ms_roads.rds")