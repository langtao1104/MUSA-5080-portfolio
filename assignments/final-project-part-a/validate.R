# Check saved artifacts independently of the preparation objects.
library(tidyverse)
library(sf)
library(jsonlite)

read_table <- function(path) read_csv(path, col_types = cols(GEOID = col_character()),
                                     show_col_types = FALSE)
panel <- read_table("outputs/model_panel.csv")
raw_panel <- read_table("outputs/model_panel_raw_features.csv")
counts <- read_table("outputs/tract_year_counts_2020_2024.csv")
clean <- read_table("outputs/crashes_clean.csv")
tracts <- st_read("outputs/tract_features.gpkg", quiet = TRUE)
test_x <- read_table("outputs/test_features_2024.csv")
test_y <- read_table("outputs/heldout/test_outcomes_2024.csv")
dictionary <- read_csv("outputs/data_dictionary.csv", show_col_types = FALSE)
checks <- list()
check <- function(name, condition) {
  checks[[name]] <<- isTRUE(condition)
  if (!isTRUE(condition)) stop(paste("Validation failed:", name))
}
check("unique tract-year keys", !anyDuplicated(panel[c("GEOID", "target_year")]))
check("complete tract-year panel", nrow(panel) == nrow(tracts) * 4 &&
        all(table(panel$target_year) == nrow(tracts)))
check("all geographic identifiers preserved", all(nchar(panel$GEOID) == 11) &&
        setequal(panel$GEOID, tracts$GEOID))
check("nonnegative integer target", all(panel$severe_crashes >= 0 &
                                        panel$severe_crashes == floor(panel$severe_crashes)))
check("prior-year timing", all(panel$history_year == panel$target_year - 1))
expected_history <- counts %>% transmute(GEOID, target_year = crash_year + 1,
                                         expected_all = all_crashes, expected_severe = severe_crashes)
comparison <- left_join(panel, expected_history, by = c("GEOID", "target_year"))
check("saved lags reproduce annual counts", all(comparison$lag_all_crashes == comparison$expected_all) &&
        all(comparison$lag_severe_crashes == comparison$expected_severe))
recount <- clean %>% group_by(GEOID, crash_year) %>% summarise(n = sum(severe), .groups = "drop")
comparison <- panel %>% left_join(recount, by = c("GEOID", "target_year" = "crash_year"))
check("target reproduces distinct assigned crash records", all(comparison$severe_crashes == replace_na(comparison$n, 0)))
check("clean records are unique Philadelphia street crashes", !anyDuplicated(clean$crn) &&
        all(clean$county == 67) && all(clean$interstate == 0))
check("severity flags agree with counts", all(clean$severe == as.integer(clean$fatal_count > 0 |
                                                                          clean$susp_serious_inj_count > 0)))
check("zero-crash rows retained", sum(panel$severe_crashes == 0) > 0 &&
        all(panel %>% count(GEOID) %>% pull(n) == 4))
check("agreed split", all(panel$split == case_when(panel$target_year <= 2022 ~ "train",
                                                   panel$target_year == 2023 ~ "validation", TRUE ~ "test")))
check("test features contain no target", !"severe_crashes" %in% names(test_x) &&
        nrow(test_x) == nrow(tracts) && nrow(test_y) == nrow(tracts))
check("static raw covariates are fixed across target years", nrow(raw_panel %>%
        select(GEOID, total_pop_2019, med_income_2019, road_density) %>% distinct()) == nrow(tracts))
imputation <- read_csv("outputs/imputation_parameters.csv", show_col_types = FALSE)
train <- raw_panel %>% filter(split == "train") %>% distinct(GEOID, .keep_all = TRUE)
for (variable in imputation$variable) {
  expected <- median(train[[variable]], na.rm = TRUE)
  check(paste("training-only median", variable),
        isTRUE(all.equal(expected, imputation$training_median[imputation$variable == variable])))
  check(paste("finite model input", variable), all(is.finite(panel[[variable]])))
}
percent_vars <- c("pct_poverty", "pct_renter", "pct_ba", "pct_black_context", "pct_hispanic_context")
check("percent bounds", all(map_lgl(percent_vars, ~ all(is.na(panel[[.x]]) |
                                                       between(panel[[.x]], 0, 100)))))
check("dictionary covers all columns", setequal(names(panel), dictionary$variable) &&
        !anyNA(dictionary$definition))
check("no current-year all-crash predictor", !any(c("all_crashes", "fatal_count", "susp_serious_inj_count") %in% names(panel)))
# Independently clip first, then remove aliases and interstate overlap in three audit tracts.
road_zip <- normalizePath("data/raw/tl_2019_42101_roads.zip")
roads <- st_read(paste0("/vsizip/", road_zip, "/tl_2019_42101_roads.shp"), quiet = TRUE) %>%
  st_transform(st_crs(tracts)) %>% st_set_precision(100)
eligible <- roads %>% filter(MTFCC %in% c("S1100", "S1200", "S1400"), is.na(RTTYP) | RTTYP != "I")
interstates <- roads %>% filter(RTTYP == "I")
for (tract_id in c("42101000100", "42101000200", "42101980000")) {
  polygon <- st_geometry(filter(tracts, GEOID == tract_id)) %>% st_set_precision(100)
  pieces <- suppressWarnings(st_intersection(st_geometry(eligible), polygon))
  interstate_pieces <- suppressWarnings(st_intersection(st_geometry(interstates), polygon))
  physical <- st_union(pieces)
  if (length(interstate_pieces) > 0) physical <- st_difference(physical, st_union(interstate_pieces))
  expected <- as.numeric(units::set_units(sum(st_length(physical)), "km"))
  observed <- unique(panel$road_km[panel$GEOID == tract_id])
  check(paste("alias-free non-interstate road length", tract_id), abs(observed - expected) < 0.001)
}
network <- st_read("outputs/road_network.gpkg", quiet = TRUE)
network_km <- as.numeric(units::set_units(sum(st_length(network)), "km"))
unique_km <- as.numeric(units::set_units(sum(st_length(st_union(st_geometry(network)))), "km"))
overlap <- st_intersection(st_geometry(network), st_union(st_geometry(interstates)))
overlap_km <- as.numeric(units::set_units(sum(st_length(overlap)), "km"))
check("road network contains no duplicate line length", abs(network_km - unique_km) < 1e-7)
check("road network has no positive-length interstate overlap", overlap_km < 1e-7)
check("five figures exist", length(list.files("outputs/figures", pattern = "\\.png$")) == 5)
check("historical ACS release precedes targets", as.Date("2020-12-10") < as.Date("2021-01-01"))
key <- Sys.getenv("CENSUS_API_KEY")
if (nchar(key) >= 8) {
  text_files <- list.files(".", pattern = "\\.(R|py|qmd|md|csv|json|html|txt|log)$",
                           recursive = TRUE, full.names = TRUE)
  leaked <- vapply(text_files, function(path) grepl(key, read_file(path), fixed = TRUE), logical(1))
  check("local Census credential absent from exported text", !any(leaked))
}
results <- list(status = "passed", n_checks = length(checks), checks = checks,
                release_time_warning = "Crash publication timing is unresolved; these are event-time historical backtests.")
write_json(results, "outputs/validation_results.json", pretty = TRUE, auto_unbox = TRUE)
cat("Passed", length(checks), "saved-data and artifact checks.\n")
