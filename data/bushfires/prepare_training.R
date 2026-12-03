# Build bushfires_training.csv.gz from the training data in Weihao (Patrick)
# Li's thesis repository, with column names matching mulgar::bushfires.
library(readr)
library(dplyr)

src <- "https://raw.githubusercontent.com/TengMCing/bushfire-paper/7a64fe4d88e2572d491dd098a035bc57fe3cf580/thesis/data/training.csv"

training <- read_csv(src, show_col_types = FALSE) |>
  mutate(
    time = as.Date(FIRE_START),
    cause = new_cause,
    log_dist_cfa = log(dist_cfa),
    log_dist_camp = log(dist_camp),
    log_dist_road = log(dist_road)
  ) |>
  # Same order as mulgar::bushfires, then the original CFA record columns
  select(
    id, lon, lat, time, FOR_CODE:FOREST, rf:amint720,
    dist_cfa, dist_camp, ws:aws_m24, dist_road,
    log_dist_cfa, log_dist_camp, log_dist_road, cause,
    EVENTID, FIRE_NAME, FIRE_DIST, FIRE_STAT, FIRE_NUM, CAUSE
  )

write_csv(training, here::here("data", "bushfires", "bushfires_training.csv.gz"))
