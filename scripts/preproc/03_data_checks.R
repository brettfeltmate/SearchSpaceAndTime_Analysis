# Setup workspace.
# Note: clears workspace, do not run if you want to retain objects in memory.
if (!require("here")) {
  install.packages("here")
}
library("here")
source(file = here("scripts/setup.R"))

# Load merged data
load(file = here("data/proc", "02_out.RData"))

#
# There are a number of ways the data could've become "messy", due to various testing conditions
# changes from one year to the next, and in general all being from student projects.
# So a very light touch is being used to determine integrity
#
# Ideally participants should demonstrate 60%+ accuracy in both tasks, but I also took
# some cursory peaks to see if there are any other biases at play. If so, what to do with them
# is decided on a case by case basis
#

# With no a prior exclusion rules, opting to just flag standouts
flagged_ids <- list(pid = character(), reason = character())


# #
# Overall trial counts
# #

dt[, .N, by = .(participant, year)][, unique(N), by = year]
# 2019: 616, 2020: 600, 2021: 624; one 2020 participant only has 23 trials.

# Note participant
id <- dt[, .N, by = participant][N == 23]$participant
overall_trial <- list(pid = id, reason = "OVERALL_TRIAL_COUNT")


# #
# Trials by search type
# #

dt[, .N, by = .(participant, year, search_type)][,
  unique(N),
  by = .(year, search_type)
]
# 308/each in 2009, 300/each in 2020, 312/each in 2021; standout is the same PID as above

# #
# Trials by stimulus similarity (target-distractor vs distractor-distractor)?
# #

dt[, .N, by = .(participant, year, target_distractor, distractor_distractor)][,
  unique(N),
  by = .(year, target_distractor, distractor_distractor)
]
# all good

# #
# Missing responses by participant
# #

NA_counts <- dt[is.na(said_present), .N, by = .(participant, year)][order(-N)]
table(NA_counts$N) # some values are a bit high
NA_counts[N >= 27] # Everything else is ~10 or less, which is only~3% of trials

# Note participants who are missing 27+ trials
missing_responses <- list(
  pid = NA_counts[N >= 27]$participant,
  reason = "MISSING_RESPONSES"
)


# #
# Overall accuracy
# #

accs <- dt[,
  .(
    accuracy = mean(!error, na.rm = TRUE)
  ),
  by = .(participant, year)
][order(-accuracy)]

# get mean, median, and range of accuracy
accs[,
  .(
    mean = mean(accuracy),
    median = median(accuracy),
    range = list(range(accuracy))
  ),
  by = year
]
accs # 13 have <70 accuracy, 4 of whom have <60 accuracy (83 total participants)

# Flag <60 accuracy
low_acc <- list(pid = accs[accuracy < 0.6]$participant, reason = "LOW_ACCURACY")


# #
# Reaction times
# #

# Overall summary
dt[,
  .(
    mean = mean(rt, na.rm = TRUE),
    median = median(rt, na.rm = TRUE),
    sd = round(sd(rt, na.rm = TRUE)),
    range = list(range(rt, na.rm = TRUE))
  ),
  by = year
] # ranges are wild

# At what bounds should RTs be clipped?

# Using cumlative accuracy function (CAF) to determine RT cutoffs
caf_out <- dt[
  !is.na(rt),
  caf(rt, !error),
  by = .(year, search_type, target_distractor, distractor_distractor, set_size)
]

caf_out[
  ,
  condition := paste0(
    "TD_",
    target_distractor,
    "|",
    "DD_",
    distractor_distractor
  )
]

ggplot(
  caf_out,
  aes(x = bin, y = mean)
) +
  geom_line() +
  geom_point(aes(size = count)) +
  facet_wrap(~year, scales = "free_x", nrow = 3)
# Wow that's a mess, try lopping off >5000ms
ggplot(
  caf_out[bin < 5000],
  aes(x = bin, y = mean)
) +
  geom_line() +
  geom_point(aes(size = count)) +
  facet_wrap(~year, scales = "free_x", nrow = 3)

# Might be best to also facet by search type
caf_out <- dt[!is.na(rt), caf(rt, !error), by = .(year, search_type)]
ggplot(
  caf_out,
  aes(x = bin, y = mean)
) +
  geom_line() +
  geom_point(aes(size = count)) +
  facet_wrap(year ~ search_type, scales = "free_x", nrow = 3)

# Add in search condition
ggplot(
  caf_out[bin < 3000],
  aes(x = bin, y = mean, color = condition)
) +
  geom_smooth(method = "loess", se = FALSE) +
  geom_point(aes(size = count), alpha = 0.1) +
  geom_hline(
    yintercept = c(0.6, 0.8),
    linetype = "dotted",
    colour = "darkgray"
  ) +
  geom_vline(
    xintercept = c(1500, 2000, 2500),
    linetype = "dotted",
    colour = "darkgray"
  ) +
  facet_wrap(year ~ search_type, scales = "free_x", nrow = 3)

# Okay what's going on here, summarize by year and search type
dt[
  rt %between% c(200, 3000),
  .(
    mean = mean(rt, na.rm = TRUE),
    sd = round(sd(rt, na.rm = TRUE)),
    median = median(rt, na.rm = TRUE),
    mad = mad(rt, na.rm = TRUE),
    range = list(range(rt, na.rm = TRUE))
  ),
  by = .(year, search_type, target_distractor, distractor_distractor)
] # 2019 has a much higher mean RT than 2020/2021, but the median is similar
dt[!is.na(rt), mean(between(rt, 200, 3000)), keyby = .(year, search_type)]
dt[
  !is.na(rt),
  mean(between(rt, 200, 3000)),
  by = .(target_distractor, distractor_distractor, year)
]


hist(dt[rt %between% c(200, 1500), rt])
dt[,
  .(
    mean = mean(rt, na.rm = TRUE),
    median = median(rt, na.rm = TRUE),
    sd = round(sd(rt, na.rm = TRUE)),
    range = list(range(rt, na.rm = TRUE))
  ),
  by = year
]
min_rt <-
  dt[, mean(between(rt, 150, 1500), na.rm = TRUE), by = year]

# Better, but means are still quite high (688, 824, 763; by year)
# Search difficulty likely plays a role here.

rts <- dt[,
  .(
    mean = round(mean(rt, na.rm = TRUE)),
    median = median(rt, na.rm = TRUE),
    sd = round(sd(rt, na.rm = TRUE)),
    range = list(range(rt, na.rm = TRUE))
  ),
  by = .(participant, year)
][order(-mean)]


# Find and flag participants missing a relatively large amount of data
View(dt[is.na(said_present), .N, by = .(participant, search_type)]) # Hmm so there's a few that stand out...
flag <- dt[is.na(said_present), .N, by = .(participant, search_type)][
  N > 18
]$participant # These ppl are missing approx 10-25%
dt[participant %in% flag, c("errant", "reasons") := .(TRUE, "MISSING DATA")]

# Find and flag participants whose error rate exceeds 40%
flag <- dt[, mean(error, na.rm = TRUE), by = .(participant, search_type)][
  V1 > 0.4
]$participant
dt[participant %in% flag, c("errant", "reasons") := .(TRUE, "HIGH ERROR RATE")]


# cumulative accuracy check by RT & year; kinda surprised by the high accuracy
# in the faster bins. 300ms is the low point which seems to balance data loss with reliability
# Choosing an upper bound is rather intractable as RTs are inflated in temporal search due to the longer presentation duration
View(dt[, caf(rt, !error), by = .(year)])

dt <- dt[rt >= 300]
save(dt, file = here("data/proc", "cleaned_data.RData"))

# TODO: check differences in stimulus type & year to see if there are meaningful differences that might inform later interpretations

