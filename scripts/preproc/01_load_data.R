if (!require("here")) {
  install.packages("here")
}
library("here")
source(file = here("scripts/setup.R"))

# Load & collate 2019 (first iteration) data
dt19 <- list.files(
  path = here("data/raw/2019"),
  full.names = TRUE,
  recursive = TRUE
) |>
  lapply(fread, sep = "\t", skip = 16) |>
  rbindlist(fill = TRUE)

# save(dt19, file = here("data/proc", "01_dt19.RData"))

# Get demographics
dt19[, length(unique(participant)), gender]
dt19[, length(unique(participant)), handedness]
dt19[, unique(age), participant][, list(
  median = median(V1),
  range = list(range(V1))
)]


# 2020 (second iteration) data
dt20 <- list.files(
  path = here("data/raw/2020"),
  full.names = TRUE,
  recursive = TRUE
) |>
  lapply(fread, sep = "\t", skip = 16) |>
  rbindlist(fill = TRUE)

# save(dt20, file = here("data/proc", "01_dt20.RData"))

dt20[, length(unique(participant)), gender]
dt20[, length(unique(participant)), handedness]
dt20[, unique(age), participant][, list(
  median = median(V1),
  range = list(range(V1))
)]

# 2021 (third iteration) data; note: conducted online due to COVID-19, so different format
dt21 <- list.files(
  path = here("data/raw/2021"),
  full.names = TRUE,
  recursive = TRUE
) |>
  lapply(fread, sep = ",") |>
  rbindlist(fill = TRUE)

# Just some brainfarts in how the data were originally logged, easier to fix here & now
dt21[, participant := SONA_ID]
dt21[set_size == "N/A", set_size := NA]
dt21[is.na(error), error := FALSE]

# save(dt21, file = here("data/proc", "01_dt21.RData"))

# Get demographics
dt21[, length(unique(participant)), sex]
dt21[, length(unique(participant)), handedness]
dt21[, unique(age), participant][, list(
  median = median(V1),
  range = list(range(V1))
)]
