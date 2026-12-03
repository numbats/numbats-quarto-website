# Update the NSW fuel price and traffic files distributed from
# data/fuel-traffic.qmd.
#
# To update:
#   1. Download the FuelCheck monthly "price history" files (xlsx or csv)
#      from https://data.nsw.gov.au/data/dataset/fuel-check into
#      data/fuel-traffic/raw/fuelcheck/. Keep all the months you want
#      included; the date range of the outputs follows these files.
#   2. Run this script from the project root: source("data/fuel-traffic/update_fuel_traffic.R")
#   3. Re-render data/fuel-traffic.qmd so the numbers on the page update.
#
# The script downloads the traffic counts, station reference and postcode
# boundaries itself, and caches them in data/fuel-traffic/raw/ (not in git).
# Station locations are geocoded with OpenStreetMap (Nominatim, max 1 request
# per second) and cached in data/fuel-traffic/station_locations.csv, so only
# new station addresses are geocoded on later runs. The first run geocodes
# about 2,500 addresses and takes around 45 minutes.

library(readxl)
library(readr)
library(dplyr)
library(tidyr)
library(stringr)
library(lubridate)
library(sf)
library(tidygeocoder)

# Settings -----------------------------------------------------------------
out_dir <- here::here("data", "fuel-traffic")
raw_dir <- file.path(out_dir, "raw")
fuel_dir <- file.path(raw_dir, "fuelcheck")
geo_cache <- file.path(out_dir, "station_locations.csv")
refresh_downloads <- FALSE   # TRUE to re-download traffic and station reference

traffic_zip_url <- "https://opendata.transport.nsw.gov.au/data/dataset/ef2b0bd2-db1e-48f3-9ea1-2bb9e6bc6504/resource/bca06c7e-30be-4a90-bc8b-c67428c0823a/download/road_traffic_counts_hourly_permanent.zip"
station_ref_url <- "https://opendata.transport.nsw.gov.au/data/dataset/ef2b0bd2-db1e-48f3-9ea1-2bb9e6bc6504/resource/c65ad7b4-0257-4cc6-953e-5299ac8d27ba/download/road_traffic_counts_station_reference.csv"
poa_url <- "https://www.abs.gov.au/statistics/standards/australian-statistical-geography-standard-asgs-edition-3/jul2021-jun2026/access-and-downloads/digital-boundary-files/POA_2021_AUST_GDA2020_SHP.zip"

dir.create(fuel_dir, recursive = TRUE, showWarnings = FALSE)
options(timeout = max(3600, getOption("timeout")))

zip_ok <- function(f) !inherits(try(unzip(f, list = TRUE), silent = TRUE), "try-error")

# Download with resume, as the large traffic zip often drops part way
download_once <- function(url, dest, refresh = refresh_downloads) {
  complete <- file.exists(dest) && (!str_ends(dest, "zip") || zip_ok(dest))
  if (refresh || !complete) {
    if (refresh) unlink(dest)
    message("Downloading ", basename(dest))
    for (attempt in 1:10) {
      res <- curl::multi_download(url, dest, resume = TRUE, progress = FALSE)
      if (!str_ends(dest, "zip") || zip_ok(dest)) break
      message("  incomplete, resuming (attempt ", attempt, ")")
    }
    if (str_ends(dest, "zip") && !zip_ok(dest)) stop("Download of ", basename(dest), " failed; rerun to resume")
  }
  dest
}

norm_address <- function(a) str_squish(str_to_upper(a))

# Fuel prices --------------------------------------------------------------
read_fuelcheck <- function(f) {
  x <- if (str_ends(f, "xlsx")) read_excel(f) else read_csv(f, show_col_types = FALSE)
  # Column names have varied slightly between months
  names(x) <- str_remove_all(names(x), "\\s")
  x |>
    transmute(
      ServiceStationName, Address, Suburb,
      Postcode = as.integer(Postcode), Brand, FuelCode,
      PriceUpdatedDate = as.POSIXct(PriceUpdatedDate, tz = "UTC"),
      Price = as.numeric(Price)
    )
}

fuel_files <- list.files(fuel_dir, pattern = "\\.(xlsx|csv)$", full.names = TRUE)
stopifnot("No FuelCheck files in raw/fuelcheck" = length(fuel_files) > 0)
raw <- bind_rows(lapply(fuel_files, read_fuelcheck)) |>
  filter(!is.na(Price)) |>
  mutate(address_key = norm_address(Address))

# One row per station (address); name and brand are the most recent ones,
# as some stations were renamed or rebranded
stations <- raw |>
  arrange(PriceUpdatedDate) |>
  summarise(
    name = last(ServiceStationName),
    brand = last(Brand),
    n_names = n_distinct(ServiceStationName),
    address = last(Address),
    suburb = str_to_title(last(Suburb)),
    postcode = last(Postcode),
    .by = address_key
  ) |>
  arrange(postcode, address_key) |>
  mutate(station_id = row_number(), .before = 1)

prices <- raw |>
  left_join(select(stations, station_id, address_key), by = "address_key") |>
  transmute(
    station_id,
    # FuelCheck times are Sydney local time; written as text so that
    # readers decide on the time zone
    datetime = format(PriceUpdatedDate, "%Y-%m-%d %H:%M:%S"),
    fuel_code = FuelCode,
    price = Price,
    brand = Brand
  ) |>
  # Address variants (e.g. different capitalisation) can repeat an update
  distinct() |>
  arrange(station_id, fuel_code, datetime)

date_range <- range(as_date(raw$PriceUpdatedDate))
message("Fuel prices: ", nrow(prices), " changes, ", nrow(stations), " stations, ",
        date_range[1], " to ", date_range[2])

# Geocoding (OpenStreetMap, cached) ----------------------------------------
road_types <- c("motorway", "trunk", "primary", "secondary", "tertiary",
                "residential", "road", "unclassified", "service",
                "living_street", "highway", "track")

geocode_osm <- function(todo) {
  # Pass 1: structured query on the street address
  todo <- todo |>
    mutate(
      street = address |>
        str_remove(",?\\s*[^,]*\\bNSW\\s*\\d{4}\\s*$") |>   # drop "SUBURB NSW 2000"
        str_remove_all("\\([^)]*\\)") |>                     # drop "(Cnr ...)"
        str_remove("^(Shop|Unit|Lot|Site)\\s*\\S+,?\\s*") |>
        str_remove(",\\s*$") |>
        str_squish(),
      state = "NSW", country = "Australia"
    )
  p1 <- todo |>
    geocode(street = street, city = suburb, postalcode = postcode,
            state = state, country = country, method = "osm",
            lat = latitude, long = longitude, full_results = TRUE, quiet = TRUE) |>
    mutate(precision = if_else(addresstype %in% road_types, "street", "address"))
  # Pass 2: suburb and postcode, for addresses that didn't match
  failed <- p1 |> filter(is.na(latitude)) |> select(names(todo))
  p2 <- if (nrow(failed) > 0) {
    failed |>
      geocode(city = suburb, postalcode = postcode, state = state, country = country,
              method = "osm", lat = latitude, long = longitude, quiet = TRUE) |>
      mutate(precision = if_else(is.na(latitude), NA_character_, "suburb"))
  }
  bind_rows(filter(p1, !is.na(latitude)), p2) |>
    transmute(address_key, latitude, longitude, precision,
              geocoded_on = as.character(Sys.Date()))
}

cache <- if (file.exists(geo_cache)) {
  read_csv(geo_cache, col_types = "cddcc")
} else {
  tibble(address_key = character(), latitude = double(), longitude = double(),
         precision = character(), geocoded_on = character())
}
todo <- stations |>
  filter(!address_key %in% cache$address_key) |>
  select(address_key, address, suburb, postcode)
if (nrow(todo) > 0) {
  message("Geocoding ", nrow(todo), " new addresses (about ",
          ceiling(nrow(todo) * 1.1 / 60), " minutes)")
  # In batches, saving after each so an interrupted run can resume
  for (b in split(todo, ceiling(seq_len(nrow(todo)) / 100))) {
    cache <- bind_rows(cache, geocode_osm(b))
    write_csv(cache, geo_cache)
  }
}

# Postcode boundaries ------------------------------------------------------
poa_gpkg <- file.path(out_dir, "nsw_postcodes.gpkg")
if (!file.exists(poa_gpkg)) {
  poa_zip <- download_once(poa_url, file.path(raw_dir, "POA_2021_AUST_GDA2020_SHP.zip"))
  poa_shp <- file.path(raw_dir, "poa")
  unzip(poa_zip, exdir = poa_shp)
  st_read(list.files(poa_shp, pattern = "\\.shp$", full.names = TRUE), quiet = TRUE) |>
    filter(str_starts(POA_CODE21, "2")) |>  # NSW and ACT postcodes
    filter(!st_is_empty(geometry)) |>
    transmute(postcode = as.integer(POA_CODE21), area_km2 = AREASQKM21) |>
    st_transform(3308) |>                   # NSW Lambert, metres
    st_simplify(preserveTopology = TRUE, dTolerance = 100) |>
    st_transform(7844) |>
    st_make_valid() |>
    st_write(poa_gpkg, quiet = TRUE)
}
nsw_poa <- st_read(poa_gpkg, quiet = TRUE)

# Snap to OpenStreetMap service stations -----------------------------------
# Address geocodes often only find the street, so where possible move each
# station to a mapped OSM service station (amenity=fuel) of the same brand
# nearby. The search radius depends on how precise the geocode was.
overpass_query <- paste0(
  '[out:json][timeout:180];area["ISO3166-2"="AU-NSW"]->.a;',
  '(node["amenity"="fuel"](area.a);way["amenity"="fuel"](area.a););out center tags;'
)
osm_fuel_file <- file.path(raw_dir, "osm_fuel_nsw.json")
if (refresh_downloads || !file.exists(osm_fuel_file)) {
  message("Downloading OSM service stations")
  # Overpass servers are often busy, so retry and fall back to a mirror
  endpoints <- rep(c("https://overpass-api.de/api/interpreter",
                     "https://overpass.kumi.systems/api/interpreter"), 3)
  for (ep in endpoints) {
    h <- curl::new_handle(
      useragent = "numbats-data (https://numbat.space)",
      postfields = paste0("data=", curl::curl_escape(overpass_query))
    )
    curl::handle_setheaders(h, "Content-Type" = "application/x-www-form-urlencoded")
    ok <- !inherits(try(curl::curl_download(ep, osm_fuel_file, handle = h), silent = TRUE), "try-error")
    if (ok) break
    message("  Overpass request failed, retrying")
    Sys.sleep(30)
  }
  if (!ok) stop("Could not download OSM service stations; rerun later")
}
el <- jsonlite::fromJSON(osm_fuel_file)$elements
osm_fuel <- tibble(
  osm_id = paste0(el$type, "/", el$id),
  lat = coalesce(el$lat, el$center$lat),
  lon = coalesce(el$lon, el$center$lon),
  text = str_to_lower(paste(el$tags$brand, el$tags$name, el$tags$operator))
)

snap_to_osm <- function(stations, osm_fuel, nsw_poa) {
  radius_km <- c(address = 1, street = 3, suburb = 8)
  squash <- \(x) str_remove_all(x, "[^a-z0-9]")
  # Brand and first word of the station name, e.g. "ampol", "7eleven"
  terms <- lapply(seq_len(nrow(stations)), \(i) {
    t <- squash(str_to_lower(c(stations$brand[i], word(stations$name[i], 1))))
    unique(t[nchar(t) >= 2 & !t %in% c("independent", "the")])
  })
  osm_txt <- squash(osm_fuel$text)
  p_osm <- st_as_sf(osm_fuel, coords = c("lon", "lat"), crs = 4326) |> st_transform(3308)
  # Where a station has a geocode, search around it; otherwise search its postcode
  p_st <- stations |>
    mutate(lat = coalesce(latitude, 0), lon = coalesce(longitude, 0)) |>
    st_as_sf(coords = c("lon", "lat"), crs = 4326) |> st_transform(3308)
  dist <- units::drop_units(st_distance(p_st, p_osm)) / 1000
  poa_3308 <- st_transform(nsw_poa, 3308) |> st_buffer(2000)
  in_poa <- st_intersects(poa_3308, p_osm)
  matches <- lapply(seq_len(nrow(stations)), \(i) {
    cand <- if (is.na(stations$precision[i])) {
      j <- match(stations$postcode[i], poa_3308$postcode)
      if (is.na(j)) integer() else in_poa[[j]]
    } else {
      which(dist[i, ] <= radius_km[[stations$precision[i]]])
    }
    cand <- cand[vapply(cand, \(k) any(str_detect(osm_txt[k], fixed(terms[[i]]))), TRUE)]
    if (length(cand) == 0) return(NULL)
    k <- if (is.na(stations$precision[i])) cand[1] else cand[which.min(dist[i, cand])]
    tibble(station_id = stations$station_id[i], osm_id = osm_fuel$osm_id[k],
           osm_lat = osm_fuel$lat[k], osm_lon = osm_fuel$lon[k],
           snap_km = if (is.na(stations$precision[i])) NA_real_ else dist[i, k],
           n_cand = length(cand))
  }) |> bind_rows()
  matches |>
    # Postcode-only searches must be unambiguous
    filter(!is.na(snap_km) | n_cand == 1) |>
    # Each OSM station is used once, by the closest FuelCheck station
    arrange(snap_km) |>
    distinct(osm_id, .keep_all = TRUE)
}

# Stations with locations and checks ---------------------------------------
stations <- stations |>
  left_join(select(cache, address_key, latitude, longitude, precision), by = "address_key")

snapped <- snap_to_osm(stations, osm_fuel, nsw_poa)
stations <- stations |>
  left_join(select(snapped, station_id, osm_id, osm_lat, osm_lon), by = "station_id") |>
  mutate(
    location = case_when(
      !is.na(osm_id) ~ "OSM service station",
      !is.na(precision) ~ paste("geocoded", precision),
      .default = NA_character_
    ),
    latitude = coalesce(osm_lat, latitude),
    longitude = coalesce(osm_lon, longitude)
  )
message("Locations: ", paste(names(table(stations$location, useNA = "ifany")),
                             table(stations$location, useNA = "ifany"), collapse = ", "))

pts <- stations |>
  filter(!is.na(latitude)) |>
  st_as_sf(coords = c("longitude", "latitude"), crs = 7844)
poa_hit <- st_join(pts, select(nsw_poa, poa = postcode), join = st_intersects) |>
  st_drop_geometry() |>
  summarise(in_postcode = any(poa == postcode, na.rm = TRUE), .by = station_id)

stations <- stations |>
  left_join(poa_hit, by = "station_id") |>
  mutate(check_location = is.na(latitude) | location == "geocoded suburb" | !in_postcode) |>
  select(station_id, name, brand, n_names, address, suburb, postcode,
         latitude, longitude, location, osm_id, in_postcode, check_location)

# Traffic ------------------------------------------------------------------
traffic_zip <- download_once(traffic_zip_url, file.path(raw_dir, "road_traffic_counts_hourly_permanent.zip"))
station_ref <- download_once(station_ref_url, file.path(raw_dir, "road_traffic_counts_station_reference.csv"))

traffic_csvs <- unzip(traffic_zip, exdir = file.path(raw_dir, "traffic"))
keep_dates <- function(x, pos) {
  x |>
    select(station_key, traffic_direction_seq, cardinal_direction_seq,
           classification_seq, date, day_of_week, public_holiday,
           school_holiday, daily_total, starts_with("hour_")) |>
    filter(as_date(date) >= date_range[1], as_date(date) <= date_range[2])
}
traffic_raw <- bind_rows(lapply(traffic_csvs, \(f) {
  message("Reading ", basename(f))
  read_csv_chunked(
    f, DataFrameCallback$new(keep_dates), chunk_size = 500000,
    col_types = cols(station_key = "c", date = "c", public_holiday = "l",
                     school_holiday = "l", .default = "?")
  )
}))
unlink(file.path(raw_dir, "traffic"), recursive = TRUE)

traffic <- traffic_raw |>
  transmute(
    station_key,
    date = as_date(date),
    weekday = wday(date, label = TRUE, week_start = 1),
    direction = case_match(traffic_direction_seq,
      0 ~ "counter-prescribed", 1 ~ "prescribed", 2 ~ "both"),
    cardinal = case_match(cardinal_direction_seq,
      1 ~ "north", 3 ~ "east", 5 ~ "south", 7 ~ "west",
      9 ~ "north and south", 10 ~ "east and west"),
    vehicle = case_match(classification_seq,
      0 ~ "unclassified", 1 ~ "all", 2 ~ "light", 3 ~ "heavy"),
    public_holiday,
    school_holiday,
    daily_total,
    n_hours = rowSums(!is.na(pick(starts_with("hour_")))),
    across(starts_with("hour_"))
  ) |>
  distinct() |>
  arrange(station_key, date, cardinal, vehicle)

sensors <- read_csv(station_ref, col_types = cols(.default = "c")) |>
  filter(station_key %in% traffic$station_key) |>
  transmute(
    station_key, station_id, name = full_name, road_name,
    road_type = road_functional_hierarchy, lanes = lane_count,
    suburb, lga, postcode = as.integer(post_code), rms_region,
    device_type, permanent = permanent_station == "1",
    latitude = as.numeric(wgs84_latitude), longitude = as.numeric(wgs84_longitude)
  ) |>
  arrange(station_key)

message("Traffic: ", nrow(traffic), " sensor-days from ", n_distinct(traffic$station_key),
        " sensors (", nrow(sensors), " with locations)")

# Write --------------------------------------------------------------------
write_csv(prices, file.path(out_dir, "fuel_prices.csv.gz"))
write_csv(stations, file.path(out_dir, "fuel_stations.csv"))
write_csv(traffic, file.path(out_dir, "traffic.csv.gz"))
write_csv(sensors, file.path(out_dir, "traffic_sensors.csv"))
message("Done. Re-render data/fuel-traffic.qmd to update the page.")
