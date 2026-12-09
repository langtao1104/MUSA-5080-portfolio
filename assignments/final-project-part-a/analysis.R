# Part A: prepare tract-year crash data and training-period exploratory figures.
library(tidyverse)
library(sf)
library(units)
library(jsonlite)

dir.create("outputs", showWarnings = FALSE)
dir.create("outputs/figures", showWarnings = FALSE)
dir.create("outputs/heldout", showWarnings = FALSE)
theme_set(theme_minimal(base_size = 12))

raw <- read_csv("data/raw/crashes_2020_2024.csv",
                col_types = cols(crn = col_character()), show_col_types = FALSE)
acs <- read_csv("data/raw/acs_2019.csv",
                col_types = cols(GEOID = col_character()), show_col_types = FALSE)
read_tiger_zip <- function(stem) {
  st_read(paste0("/vsizip/", normalizePath(paste0("data/raw/", stem, ".zip")),
                 "/", stem, ".shp"), quiet = TRUE)
}
tracts <- read_tiger_zip("tl_2019_42_tract") %>%
  filter(COUNTYFP == "101") %>%
  select(GEOID, tract_name = NAMELSAD, ALAND, AWATER) %>% st_transform(2272)
if (any(!st_is_valid(tracts))) tracts <- st_make_valid(tracts)
stopifnot(!anyDuplicated(tracts$GEOID), setequal(tracts$GEOID, acs$GEOID))

# PennDOT identifies Philadelphia as 67; Census FIPS identifies it as 101.
county_crashes <- raw %>% filter(county == 67)
# The source layer already excludes interstate crashes; this filter confirms it
# and is expected to remove zero records (see cleaning_audit.csv).
street_crashes <- county_crashes %>% filter(interstate == 0)
duplicate_ids <- street_crashes %>% count(crn) %>% filter(n > 1)
write_csv(duplicate_ids, "outputs/duplicate_crash_ids.csv")
stopifnot(!anyNA(street_crashes$crn), nrow(duplicate_ids) == 0,
          all(street_crashes$fatal_or_susp_serious_inj %in% c(0, 1)))
valid_location <- street_crashes %>%
  filter(is.finite(longitude), is.finite(latitude),
         between(longitude, -180, 180), between(latitude, -90, 90))
points <- st_as_sf(valid_location, coords = c("longitude", "latitude"),
                   crs = 4326, remove = FALSE) %>% st_transform(2272)
join_counts <- lengths(st_intersects(points, tracts))
points$tract_matches <- join_counts
joined <- st_join(points, tracts %>% select(GEOID), join = st_intersects, left = TRUE)

# On a shared boundary, assign one crash once using the smallest matching GEOID.
joined <- joined %>% arrange(crn, GEOID) %>% distinct(crn, .keep_all = TRUE)
unmatched <- joined %>% filter(is.na(GEOID))
# Distance from each unmatched point to the fixed city tract boundary (meters).
# Unmatched points close to the edge suggest boundary-road geocoding, not random loss.
city_outline <- st_union(tracts)
unmatched$dist_to_city_m <- as.numeric(set_units(st_distance(unmatched, city_outline)[, 1], "m"))
write_csv(st_drop_geometry(unmatched), "outputs/unmatched_crashes.csv")
crashes <- joined %>% filter(!is.na(GEOID)) %>%
  mutate(severe = as.integer(fatal_or_susp_serious_inj == 1))
write_csv(st_drop_geometry(crashes), "outputs/crashes_clean.csv")

audit <- tibble(
  step = c("API records, 2020-2024", "Philadelphia county (PennDOT 67)",
           "Non-interstate records", "Valid point locations", "Assigned to one historical tract"),
  n_retained = c(nrow(raw), nrow(county_crashes), nrow(street_crashes),
                 nrow(valid_location), nrow(crashes))
) %>% mutate(n_removed_this_step = lag(n_retained) - n_retained)
write_csv(audit, "outputs/cleaning_audit.csv")
year_quality <- joined %>% st_drop_geometry() %>% group_by(crash_year) %>%
  summarise(n_valid_locations = n(), n_unmatched = sum(is.na(GEOID)),
            severe_unmatched = sum(fatal_or_susp_serious_inj == 1 & is.na(GEOID)),
            .groups = "drop")
write_csv(year_quality, "outputs/location_audit_by_year.csv")
severity_check <- street_crashes %>% summarise(
  n_flag_mismatch = sum((fatal_count > 0 | susp_serious_inj_count > 0) !=
                         (fatal_or_susp_serious_inj == 1), na.rm = TRUE)
)
write_csv(severity_check, "outputs/severity_flag_check.csv")
# PennDOT max_severity_level: 1 killed, 2 suspected serious, 3 suspected minor,
# 4 possible, 8 injury of unknown severity, 9 unknown, 0 no injury.
severity_levels <- street_crashes %>% count(crash_year, max_severity_level) %>%
  group_by(crash_year) %>% mutate(share_pct = n / sum(n) * 100) %>% ungroup()
write_csv(severity_levels, "outputs/severity_level_audit.csv")

# Keep every tract-year, including years with no recorded crashes.
counts <- crashes %>% st_drop_geometry() %>% group_by(GEOID, crash_year) %>%
  summarise(all_crashes = n(), severe_crashes = sum(severe),
            pedestrian_crashes = sum(pedestrian == 1, na.rm = TRUE),
            bicycle_crashes = sum(bicycle == 1, na.rm = TRUE), .groups = "drop")
annual <- crossing(GEOID = tracts$GEOID, crash_year = 2020:2024) %>%
  left_join(counts, by = c("GEOID", "crash_year")) %>%
  mutate(across(c(all_crashes, severe_crashes, pedestrian_crashes, bicycle_crashes),
                ~ replace_na(.x, 0L)))
write_csv(annual, "outputs/tract_year_counts_2020_2024.csv")

# Historic road geometry avoids using infrastructure mapped after the target years.
roads_raw <- read_tiger_zip("tl_2019_42101_roads") %>% st_transform(2272)
roads <- roads_raw %>%
  filter(MTFCC %in% c("S1100", "S1200", "S1400"), is.na(RTTYP) | RTTYP != "I") %>%
  select(LINEARID, MTFCC, RTTYP)
interstates <- roads_raw %>% filter(RTTYP == "I")
# Route aliases can duplicate the same line or retain an interstate under another name.
# A 0.01-foot overlay grid prevents floating-point slivers on coincident lines.
road_network <- st_union(st_set_precision(st_geometry(roads), 100))
interstate_network <- st_union(st_set_precision(st_geometry(interstates), 100))
road_network <- st_difference(road_network, interstate_network)
st_write(st_sf(network_id = 1, geometry = road_network), "outputs/road_network.gpkg",
          delete_dsn = TRUE, quiet = TRUE)
road_parts <- suppressWarnings(st_intersection(st_sf(geometry = road_network),
                                                tracts %>% select(GEOID) %>% st_set_precision(100)))
road_parts$length_km <- as.numeric(set_units(st_length(road_parts), "km"))
road_lengths <- road_parts %>% st_drop_geometry() %>% group_by(GEOID) %>%
  summarise(road_km = sum(length_km), .groups = "drop")

# Rates use their proper ACS universes, not total population for every denominator.
tract_features <- tracts %>% left_join(acs, by = "GEOID") %>%
  left_join(road_lengths, by = "GEOID") %>%
  mutate(
    road_km = replace_na(road_km, 0),
    land_area_km2 = as.numeric(ALAND) / 1e6,
    total_pop_2019 = total_popE,
    pop_density = if_else(land_area_km2 > 0, total_popE / land_area_km2, NA_real_),
    road_density = if_else(land_area_km2 > 0, road_km / land_area_km2, NA_real_),
    med_income_2019 = med_incomeE,
    pct_poverty = if_else(poverty_totalE > 0, poverty_countE / poverty_totalE * 100, NA_real_),
    pct_renter = if_else(occupied_unitsE > 0, renter_unitsE / occupied_unitsE * 100, NA_real_),
    pct_ba = if_else(edu_totalE > 0,
                     (baE + maE + professionalE + phdE) / edu_totalE * 100, NA_real_),
    median_age_2019 = median_ageE,
    pct_black_context = if_else(total_popE > 0, black_popE / total_popE * 100, NA_real_),
    pct_hispanic_context = if_else(ethnicity_totalE > 0,
                                  hispanic_popE / ethnicity_totalE * 100, NA_real_),
    income_moe_2019 = med_incomeM,
    income_cv_2019 = if_else(med_incomeE > 0, (med_incomeM / 1.645) / med_incomeE * 100, NA_real_),
    nonresidential = as.integer(total_popE == 0)
  )
stopifnot(nrow(tract_features) == nrow(tracts), !anyNA(tract_features$total_pop_2019))
st_write(tract_features, "outputs/tract_features.gpkg", delete_dsn = TRUE, quiet = TRUE)

feature_names <- c("total_pop_2019", "land_area_km2", "pop_density", "road_km",
                   "road_density", "med_income_2019", "pct_poverty", "pct_renter",
                   "pct_ba", "median_age_2019", "pct_black_context", "pct_hispanic_context",
                   "income_moe_2019", "income_cv_2019", "nonresidential")
static <- tract_features %>% st_drop_geometry() %>%
  select(GEOID, NAME, all_of(feature_names))
write_csv(static, "outputs/tract_features_raw.csv")
missingness <- static %>% summarise(across(all_of(feature_names), ~ sum(is.na(.x)))) %>%
  pivot_longer(everything(), names_to = "variable", values_to = "n_tracts_missing")
write_csv(missingness, "outputs/feature_missingness.csv")

# A target year t is joined only to crash history from t-1.
history <- annual %>% transmute(
  GEOID, target_year = crash_year + 1L, history_year = crash_year,
  lag_all_crashes = all_crashes, lag_severe_crashes = severe_crashes,
  lag_pedestrian_crashes = pedestrian_crashes, lag_bicycle_crashes = bicycle_crashes
)
panel <- annual %>% filter(crash_year %in% 2021:2024) %>%
  transmute(GEOID, target_year = crash_year, severe_crashes) %>%
  left_join(history, by = c("GEOID", "target_year")) %>%
  left_join(static, by = "GEOID") %>%
  mutate(split = case_when(target_year <= 2022 ~ "train", target_year == 2023 ~ "validation",
                            target_year == 2024 ~ "test")) %>%
  arrange(target_year, GEOID)
write_csv(panel, "outputs/model_panel_raw_features.csv")

# Convenience imputation uses only the training tracts and never uses outcomes.
impute_vars <- c("pop_density", "road_density", "med_income_2019", "pct_poverty",
                  "pct_renter", "pct_ba", "median_age_2019")
train_static <- panel %>% filter(split == "train") %>% distinct(GEOID, .keep_all = TRUE)
imputation <- tibble(variable = impute_vars,
                     training_median = map_dbl(impute_vars, ~ median(train_static[[.x]], na.rm = TRUE)))
stopifnot(all(is.finite(imputation$training_median)))
# A missingness flag is created only when the variable has missing values;
# an all-zero flag would be a constant column and break a regression.
for (variable in impute_vars) {
  if (any(is.na(panel[[variable]]))) {
    panel[[paste0(variable, "_missing")]] <- as.integer(is.na(panel[[variable]]))
  }
  panel[[variable]][is.na(panel[[variable]])] <-
    imputation$training_median[imputation$variable == variable]
}
# Flags identical to nonresidential carry no extra information in a regression.
flag_vars <- str_subset(names(panel), "_missing$")
duplicate_flags <- flag_vars[map_lgl(flag_vars, ~ identical(panel[[.x]], panel$nonresidential))]
panel <- panel %>% mutate(
  income_10k = med_income_2019 / 10000,
  log1p_lag_all = log1p(lag_all_crashes),
  log1p_lag_severe = log1p(lag_severe_crashes),
  log1p_pop_density = log1p(pop_density), log1p_road_density = log1p(road_density)
)
write_csv(imputation, "outputs/imputation_parameters.csv")
write_csv(panel, "outputs/model_panel.csv")
saveRDS(panel, "outputs/model_panel.rds")
write_csv(filter(panel, split == "train"), "outputs/train_2021_2022.csv")
write_csv(filter(panel, split == "validation"), "outputs/validation_2023.csv")
write_csv(filter(panel, split == "test") %>% select(-severe_crashes),
          "outputs/test_features_2024.csv")
write_csv(filter(panel, split == "test") %>% select(GEOID, target_year, severe_crashes),
          "outputs/heldout/test_outcomes_2024.csv")

definitions <- c(
  GEOID = "Eleven-character tract identifier; preserve leading zeros.",
  target_year = "Calendar year whose severe crash count is predicted.",
  severe_crashes = "Distinct assigned crashes with the fatal-or-suspected-serious-injury flag equal to 1; outcome only.",
  history_year = "Crash feature event year; exactly target_year minus one.",
  lag_all_crashes = "All eligible recorded crashes in the same tract in the prior year; count.",
  lag_severe_crashes = "Severe crashes in the same tract in the prior year; count.",
  lag_pedestrian_crashes = "Prior-year crashes with pedestrian involvement; count.",
  lag_bicycle_crashes = "Prior-year crashes with bicycle involvement; count.",
  NAME = "ACS tract name, for display only.",
  total_pop_2019 = "2015-2019 ACS total population estimate; people.",
  land_area_km2 = "TIGER/Line 2019 ALAND converted from square meters to square kilometers.",
  pop_density = "2019 ACS total population divided by tract land area; people per land km2.",
  road_km = "2019 mapped primary, secondary and local non-interstate road length intersecting the tract; km; shared boundary roads may count for both neighbors.",
  road_density = "Selected mapped road length divided by land area; road km per land km2.",
  med_income_2019 = "2015-2019 ACS median household income; 2019 inflation-adjusted USD.",
  pct_poverty = "ACS people below poverty divided by the population with poverty status determined; percent.",
  pct_renter = "Renter-occupied units divided by all occupied housing units; percent.",
  pct_ba = "People age 25+ with at least a bachelor's degree divided by all people age 25+; percent.",
  median_age_2019 = "2015-2019 ACS median age; years.",
  pct_black_context = "Black-alone ACS population share; percent; retained for Part C context, not a default predictor.",
  pct_hispanic_context = "Hispanic-or-Latino ACS population share; percent; retained for Part C context, not a default predictor.",
  income_moe_2019 = "ACS 90-percent margin of error for median household income; USD; context only.",
  income_cv_2019 = "100 times (income MOE / 1.645) / income estimate; percent; context only.",
  nonresidential = "1 if 2019 ACS total population is zero, otherwise 0; all tracts remain in the panel.",
  split = "train for 2021-2022, validation for 2023, test for 2024; not a predictor.",
  income_10k = "Median household income rescaled to USD 10,000 units.",
  log1p_lag_all = "Natural logarithm of one plus prior-year all-crash count.",
  log1p_lag_severe = "Natural logarithm of one plus prior-year severe-crash count.",
  log1p_pop_density = "Natural logarithm of one plus population density.",
  log1p_road_density = "Natural logarithm of one plus road density."
)
dictionary <- tibble(variable = names(panel)) %>% mutate(
  definition = unname(definitions[variable]),
  role = case_when(variable == "severe_crashes" ~ "outcome",
                   variable %in% c("GEOID", "NAME", "split", "history_year", "target_year") ~ "identifier_or_split",
                   str_detect(variable, "context|moe|cv") ~ "context_only",
                   TRUE ~ "candidate_predictor"),
  timing_note = case_when(str_detect(variable, "lag_") ~ "Event-time lag verified; public release-time availability unverified.",
                          str_detect(variable, "_missing$") ~ "Missingness flag created without using outcomes.",
                          role == "outcome" ~ "Target-year outcome; never use as a predictor.",
                          role == "identifier_or_split" ~ "Administrative field.",
                          TRUE ~ "Historic 2019 covariate or transformation; held fixed.")
)
dictionary$definition[str_detect(dictionary$variable, "_missing$")] <-
  paste("1 if the original", str_remove(dictionary$variable[str_detect(dictionary$variable, "_missing$")], "_missing$"),
        "was missing, otherwise 0. Median filling uses training tracts only.")
dictionary$definition[dictionary$variable %in% duplicate_flags] <-
  paste(dictionary$definition[dictionary$variable %in% duplicate_flags],
        "Identical to nonresidential in this run; include at most one of these in a regression to avoid perfect collinearity.")
stopifnot(!anyNA(dictionary$definition))
write_csv(dictionary, "outputs/data_dictionary.csv")

# Explore history and training outcomes only. Later labels stay out of these figures.
annual_eda <- annual %>% filter(crash_year <= 2022) %>% group_by(crash_year) %>%
  summarise(all_crashes = sum(all_crashes), severe_crashes = sum(severe_crashes), .groups = "drop")
write_csv(annual_eda, "outputs/annual_eda_2020_2022.csv")
train <- filter(panel, split == "train")
training_map <- annual %>% filter(crash_year %in% 2021:2022) %>% group_by(GEOID) %>%
  summarise(mean_severe = mean(severe_crashes), .groups = "drop") %>%
  right_join(tracts, by = "GEOID") %>% st_as_sf()

p1 <- annual_eda %>% pivot_longer(c(all_crashes, severe_crashes),
                                  names_to = "measure", values_to = "n") %>%
  mutate(measure = recode(measure, all_crashes = "All recorded street crashes",
                          severe_crashes = "Fatal or suspected-serious-injury crashes")) %>%
  ggplot(aes(crash_year, n)) + geom_col(fill = "#276678", width = 0.65) +
  geom_text(aes(label = scales::comma(n)), vjust = -0.4, size = 3.5) +
  facet_wrap(~measure, scales = "free_y", ncol = 1) +
  scale_x_continuous(breaks = 2020:2022) + scale_y_continuous(expand = expansion(mult = c(0, .15))) +
  labs(title = "Recorded crashes in the history and training period", x = "Event year",
       y = "Number of crashes", caption = "Philadelphia non-interstate crashes assigned to 2010-vintage tracts.")
ggsave("outputs/figures/01_annual_history_training.png", p1, width = 8, height = 6, dpi = 160, bg = "white")

p2 <- ggplot(training_map) + geom_sf(aes(fill = mean_severe), color = "white", linewidth = .08) +
  scale_fill_viridis_c(option = "C", name = "Crashes / year") + theme_void() +
  labs(title = "Where severe crashes occurred in the training period",
       subtitle = "Mean annual severe crash count, 2021-2022",
       caption = "Counts describe recorded burden, not risk per trip. Historical tract boundaries are held fixed.")
ggsave("outputs/figures/02_training_severe_map.png", p2, width = 7, height = 7, dpi = 160, bg = "white")

p3 <- ggplot(train, aes(severe_crashes)) +
  geom_histogram(binwidth = 1, boundary = -.5, fill = "#276678", color = "white") +
  labs(title = "Distribution of annual severe crash counts", subtitle = "Training tract-years, 2021-2022; zero counts retained",
       x = "Severe crashes per tract-year", y = "Number of tract-years")
ggsave("outputs/figures/03_training_count_distribution.png", p3, width = 8, height = 5, dpi = 160, bg = "white")

# Use unfilled covariates so median-filled tracts do not appear as real observations.
train_raw <- read_csv("outputs/model_panel_raw_features.csv",
                      col_types = cols(GEOID = col_character()), show_col_types = FALSE) %>%
  filter(split == "train") %>% mutate(income_10k = med_income_2019 / 10000)
p4 <- train_raw %>% select(severe_crashes, lag_severe_crashes, pop_density, road_density, income_10k) %>%
  pivot_longer(-severe_crashes, names_to = "predictor", values_to = "value") %>%
  mutate(predictor = recode(predictor, lag_severe_crashes = "Prior-year severe crashes (count)",
                           pop_density = "2019 population density (people / land km2)",
                           road_density = "2019 road density (road km / land km2)",
                           income_10k = "2019 median household income (USD 10,000)")) %>%
  filter(!is.na(value)) %>%
  ggplot(aes(value, severe_crashes)) + geom_point(alpha = .25, color = "#276678", size = 1.1) +
  facet_wrap(~predictor, scales = "free_x", ncol = 2) +
  labs(title = "Candidate predictors and training outcomes", x = NULL,
       y = "Severe crashes per tract-year", caption = "Descriptive associations only; unfilled covariates (tracts with missing income omitted). No held-out outcomes used.")
ggsave("outputs/figures/04_training_predictor_relationships.png", p4, width = 10, height = 7, dpi = 160, bg = "white")

p5 <- ggplot(tract_features) + geom_sf(aes(fill = road_density), color = "white", linewidth = .08) +
  scale_fill_viridis_c(name = "Road km /\nland km2", na.value = "grey85") + theme_void() +
  labs(title = "Historic mapped street density", subtitle = "2019 TIGER/Line; primary, secondary and local roads; interstates excluded",
       caption = "Shared boundary roads can contribute to both neighboring tracts. Missing denominators are grey.")
ggsave("outputs/figures/05_historic_road_density.png", p5, width = 7, height = 7, dpi = 160, bg = "white")

split_summary <- panel %>% count(split, target_year, name = "n_tracts")
train_summary <- train %>% summarise(n_tract_years = n(), n_tracts = n_distinct(GEOID),
                                    severe_total = sum(severe_crashes), mean_count = mean(severe_crashes),
                                    variance_count = var(severe_crashes),
                                    zero_pct = mean(severe_crashes == 0) * 100)
write_csv(split_summary, "outputs/split_summary.csv")
write_csv(train_summary, "outputs/training_summary.csv")
metrics <- list(
  n_raw = nrow(raw), n_philadelphia = nrow(county_crashes), n_noninterstate = nrow(street_crashes),
  n_valid_location = nrow(valid_location), n_assigned = nrow(crashes), n_unmatched = nrow(unmatched),
  n_severe_unmatched = sum(unmatched$fatal_or_susp_serious_inj == 1),
  n_boundary_matches = sum(join_counts > 1), n_tracts = nrow(tracts), n_panel = nrow(panel),
  n_roads_raw = nrow(roads_raw), n_roads_selected = nrow(roads),
  road_network_km = as.numeric(set_units(sum(st_length(road_network)), "km")),
  road_interstate_overlap_km = as.numeric(set_units(sum(st_length(
    st_intersection(road_network, interstate_network))), "km")),
  summed_tract_road_km = sum(tract_features$road_km),
  n_severity_mismatch = severity_check$n_flag_mismatch,
  n_unmatched_within_100m = sum(unmatched$dist_to_city_m <= 100),
  n_unmatched_over_1km = sum(unmatched$dist_to_city_m > 1000),
  unknown_severity_pct = round(mean(street_crashes$max_severity_level %in% c(8, 9)) * 100, 1),
  n_records_2023 = sum(street_crashes$crash_year == 2023),
  n_records_2024 = sum(street_crashes$crash_year == 2024),
  duplicate_missing_flags = duplicate_flags,
  n_nonresidential = sum(static$nonresidential), n_features_imputed = sum(missingness$n_tracts_missing[missingness$variable %in% impute_vars]),
  training = as.list(train_summary[1, ]),
  acs_release_date = "2020-12-10", geography = "2019 TIGER/Line, 2010-vintage census tracts",
  future_information_check = "Event-time lags pass. Historical public crash release dates remain unverified."
)
write_json(metrics, "outputs/metrics.json", auto_unbox = TRUE, pretty = TRUE)
saveRDS(list(metrics = metrics, audit = audit, splits = split_summary,
             missingness = missingness, train_summary = train_summary,
             imputation = imputation), "outputs/report_data.rds")
writeLines(capture.output(sessionInfo()), "outputs/session_info.txt")
cat("Part A analysis completed:", nrow(tracts), "tracts and", nrow(panel), "target-year rows.\n")
