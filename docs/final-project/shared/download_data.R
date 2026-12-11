# Download public inputs once. Existing raw files are never overwritten.
library(tidyverse)
library(sf)
library(httr)
library(jsonlite)
library(tidycensus)

options(timeout = 180)
dir.create("data/raw", recursive = TRUE, showWarnings = FALSE)
dir.create("reference", showWarnings = FALSE)
dir.create("outputs", showWarnings = FALSE)

layer_url <- paste0("https://services.arcgis.com/fLeGjb7u4uXqeF9q/arcgis/rest/",
                    "services/collision_crash_2020_2024/FeatureServer/0")

get_json <- function(url, query = list()) {
  response <- RETRY("GET", url, query = query, times = 3,
                    timeout(120), quiet = TRUE)
  stop_for_status(response)
  value <- fromJSON(content(response, "text", encoding = "UTF-8"),
                    simplifyVector = FALSE)
  if (!is.null(value$error)) stop("The public ArcGIS service returned an error.")
  value
}

save_download <- function(url, path) {
  if (file.exists(path)) return(invisible(path))
  response <- RETRY("GET", url, write_disk(paste0(path, ".partial"), overwrite = TRUE),
                    times = 3, timeout(180), quiet = TRUE)
  stop_for_status(response)
  stopifnot(file.rename(paste0(path, ".partial"), path))
  invisible(path)
}

crash_path <- "data/raw/crashes_2020_2024.csv"
if (!file.exists(crash_path)) {
  metadata <- get_json(layer_url, list(f = "json"))
  write_json(metadata, "reference/crash_layer_metadata.json", auto_unbox = TRUE,
             pretty = TRUE)
  where <- "crash_year >= 2020 AND crash_year <= 2024"
  n_expected <- get_json(paste0(layer_url, "/query"),
                         list(where = where, returnCountOnly = "true", f = "json"))$count
  fields <- c("objectid", "crn", "county", "crash_year", "crash_month",
              "dec_latitude", "dec_longitude", "interstate",
              "fatal_or_susp_serious_inj", "fatal_count", "susp_serious_inj_count",
              "max_severity_level", "pedestrian", "bicycle")
  pages <- list()
  offsets <- seq(0, n_expected - 1, by = 2000)
  for (i in seq_along(offsets)) {
    page <- get_json(paste0(layer_url, "/query"), list(
      where = where, outFields = paste(fields, collapse = ","),
      outSR = 4326, returnGeometry = "true", orderByFields = "objectid ASC",
      resultOffset = offsets[i], resultRecordCount = 2000, f = "json"
    ))
    pages[[i]] <- map_dfr(page$features, function(feature) {
      attributes <- map(feature$attributes, function(x) if (is.null(x)) NA_real_ else x)
      as_tibble(attributes) %>% mutate(
        longitude = if (is.null(feature$geometry$x)) NA_real_ else feature$geometry$x,
        latitude = if (is.null(feature$geometry$y)) NA_real_ else feature$geometry$y
      )
    })
    cat("Downloaded crash page", i, "of", length(offsets), "\n")
  }
  crashes <- bind_rows(pages)
  stopifnot(nrow(crashes) == n_expected,
            n_distinct(crashes$objectid) == n_expected)
  write_csv(crashes, crash_path)
  coverage <- crashes %>% count(county, crash_year, name = "n_records")
  write_csv(coverage, "reference/api_county_year_coverage.csv")
}

# The user's existing Census key stays in the R environment and is not exported.
acs_path <- "data/raw/acs_2019.csv"
if (!file.exists(acs_path)) {
  variables <- c(
    total_pop = "B01003_001", med_income = "B19013_001", median_age = "B01002_001",
    poverty_total = "B17001_001", poverty_count = "B17001_002",
    occupied_units = "B25003_001", renter_units = "B25003_003",
    edu_total = "B15003_001", ba = "B15003_022", ma = "B15003_023",
    professional = "B15003_024", phd = "B15003_025",
    black_pop = "B02001_003", ethnicity_total = "B03003_001",
    hispanic_pop = "B03003_003"
  )
  acs <- tryCatch(
    get_acs(geography = "tract", state = "PA", county = "Philadelphia",
            variables = variables, year = 2019, survey = "acs5", output = "wide",
            geometry = FALSE, show_call = FALSE, progress_bar = FALSE),
    error = function(e) stop("ACS download failed. Check Census connectivity and the locally configured key; no key has been written to this project.")
  )
  write_csv(acs, acs_path)
  write_csv(tibble(alias = names(variables), acs_variable = unname(variables)),
            "reference/acs_variable_codes.csv")
}

tract_url <- "https://www2.census.gov/geo/tiger/TIGER2019/TRACT/tl_2019_42_tract.zip"
road_url <- "https://www2.census.gov/geo/tiger/TIGER2019/ROADS/tl_2019_42101_roads.zip"
save_download(tract_url, "data/raw/tl_2019_42_tract.zip")
save_download(road_url, "data/raw/tl_2019_42101_roads.zip")

sources <- tribble(
  ~input, ~source_url, ~vintage, ~availability_note,
  "Crash records", layer_url, "2020-2024 events; current archived download",
  "Event year is known; exact historical publication dates are not verified.",
  "ACS estimates", "https://api.census.gov/data/2019/acs/acs5", "2015-2019 ACS 5-year",
  "Released December 10, 2020, before the earliest target year.",
  "Tract geometry", tract_url, "2019 TIGER/Line; 2010-vintage census tracts",
  "A single historical boundary system is used throughout.",
  "Road geometry", road_url, "2019 TIGER/Line roads",
  "Historic mapped infrastructure, held fixed for all target years."
)
write_csv(sources, "reference/data_sources.csv")
if (!file.exists("reference/downloaded_at.txt")) {
  writeLines(as.character(Sys.time()), "reference/downloaded_at.txt")
}
cat("All raw public inputs are available. No credentials were exported.\n")
