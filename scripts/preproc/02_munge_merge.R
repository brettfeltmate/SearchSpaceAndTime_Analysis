# Setup workspace.
# Note: clears workspace, do not run if you want to retain objects in memory.
if (!require("here")) {
  install.packages("here")
}
library("here")
source(file = here("scripts/setup.R"))

# Load data
load(here("data/proc", "01_dt19.RData"))
load(here("data/proc", "01_dt20.RData"))
load(here("data/proc", "01_dt21.RData"))

# Label year of collection
dt19$year <- "2019"
dt20$year <- "2020"
dt21$year <- "2021"

# Merge (task specific) response columns, no need to be separate
dt19[
  ,
  response := fcase(
    is.na(spatial_response), temporal_response,
    is.na(temporal_response), spatial_response
  )
]
dt19[, c("spatial_response", "temporal_response") := NULL]

# Similarly, collapse RT columns
dt19[
  ,
  rt := fcase(
    is.na(spatial_rt), temporal_rt,
    is.na(temporal_rt), spatial_rt
  )
]
dt19[, c("spatial_rt", "temporal_rt") := NULL]

# Label response errors
dt19$error <- NA
dt19[response != "None", error := response != present_absent]

# in 2021 missing responses were left blank, whereas other years use 'None'
dt21[response == "", response := "None"]

# Remove superfluous columns, which otherwise prevent rbindlist from working
# NOTE: Ignore warnings about non-present columns
drop_cols <- c(
  "random_seed",
  "gender",
  "sex",
  "age",
  "handedness",
  "practicing",
  "target_time",
  "target_onset",
  "stream_duration",
  "SONA_ID"
)
dt19[, (drop_cols) := NULL]
dt20[, (drop_cols) := NULL]
dt21[, (drop_cols) := NULL]

# Now that tables are congruent, merge for further processing
dt <- rbindlist(list(dt19, dt20, dt21), use.names = TRUE)

# Find shortest ID length (for participant IDs) that preserves uniqueness
id_len <- 4
while (
  length(unique(dt$participant)) >
    length(unique(substr(dt$participant, 1, id_len)))
) {
  id_len <- id_len + 1
}
dt[, participant := substr(participant, 1, id_len)]

# Clear unneeded objects
rm(list = c("dt19", "dt20", "dt21", "drop_cols"))

# Refactor, matching up labels across years
dt[target_distractor %in% c("homo", "hi", "high"), target_distractor := "HIGH"]
dt[target_distractor %in% c("hetero", "lo", "low"), target_distractor := "LOW"]
dt[
  distractor_distractor %in% c("homo", "hi", "high"),
  distractor_distractor := "HIGH"
]
dt[
  distractor_distractor %in% c("hetero", "lo", "low"),
  distractor_distractor := "LOW"
]

dt[search_type %in% c("space", "spatial"), search_type := "SPATIAL"]
dt[search_type %in% c("time", "temporal"), search_type := "TEMPORAL"]

dt[stimulus_type == "lines", stimulus_type := "LINE"]
dt[stimulus_type %in% c("COLOR", "colour"), stimulus_type := "COLOUR"]

# Ensure trial/task factors are appropriately & consistently leveled
dt[, set_size := factor(set_size, levels = c("8", "12", "16"))]
dt[, target_distractor := factor(target_distractor, levels = c("LOW", "HIGH"))]
dt[
  ,
  distractor_distractor := factor(
    distractor_distractor,
    levels = c("HIGH", "LOW")
  )
]

# Ostensibly unnecessary, but just in case
dt[, year := factor(year, levels = c("2019", "2020", "2021"))]
dt[, search_type := factor(search_type)]
dt[, stimulus_type := factor(stimulus_type)]

# If we do end up using modelling, it's easier if these columns are numeric
dt[, was_present := as.numeric(present_absent == "present")]
dt[response != "None", said_present := as.numeric(response == "present")]
dt[, c("present_absent", "response") := NULL]

# Round RTs to nearest ms
dt[, rt := round(rt)]

# Label hits/misses/FAs/CRs
dt$outcome <- factor(levels = c("HIT", "MISS", "CR", "FA"))
dt[
  ,
  outcome := fcase(
    said_present & was_present, "HIT", # Correctly said present
    !said_present & was_present, "MISS", # Incorrectly said absent
    !said_present & !was_present, "CR", # Correctly said absent
    said_present & !was_present, "FA" # Incorrectly said present
  )
]

# And that's a wrap
save(dt, file = here("data/proc", "02_out.RData"))
