#
# Condition descriptives (mean, CI) for colour search, 2019
#

# Setup
if (!require("here")) {
  install.packages("here")
}
library("here")
source(file = here("scripts", "setup.R"))
load(file = here("data/proc/omnibus", "cleaned_data.RData"))
dt19c <- dt[year == "2019" & stimulus_type == "COLOUR"]
rm(dt)


#
# Compute d'
#

# Tally response outcomes
dt19c_tally <- dt19c[
  # First tally up outcomes as-is
  ,
  .(
    HIT = sum(outcome == "HIT"),
    MISS = sum(outcome == "MISS"),
    FA = sum(outcome == "FA"),
    CR = sum(outcome == "CR")
  ),
  by = .(participant, search_type, target_distractor, distractor_distractor)
]

# Compute hit & FA rates, applying log-linear adjustment to account for low FA counts (ala Hautus 1995)
dt19c_rates <- dt19c_tally[,
  .(
    hit_rate = (HIT + 0.5) / (HIT + MISS + 1),
    fa_rate = (FA + 0.5) / (FA + CR + 1)
  ),
  by = .(participant, search_type, target_distractor, distractor_distractor)
]

# From rates, compute dprime
dt19c_dp <- dt19c_rates[,
  .(dprime = qnorm(hit_rate) - qnorm(fa_rate)),
  by = .(participant, search_type, target_distractor, distractor_distractor)
]
# save(dt19c_dp, file=here('data/proc', 'dt19c_dp.RData'))

# Bootstrap 95% CIs of dprime (bootCI defined in helper_functions.R)
dt19c_CIs <- dt19c_dp[,
  bootCI(dprime),
  by = .(search_type, target_distractor, distractor_distractor)
]

dt19c_cors <- dt19c_dp[,
  .(
    r = cor(dprime[search_type == "SPATIAL"], dprime[search_type == "TEMPORAL"])
  ),
  by = .(target_distractor, distractor_distractor)
]
# save(dt19c_cors, file=here('data/proc/2019', 'dt19c_cors.RData'))

# Grouping variable which captures full design
dt19c_CIs[
  ,
  `Target-Distractor vs. Distractor-Distractor` := factor(
    paste(target_distractor, distractor_distractor),
    levels = c("LOW HIGH", "LOW LOW", "HIGH HIGH", "HIGH LOW")
  )
]
# save(dt19c_CIs, file=here('data/proc/2019', 'dt19c_CIs.RData'))

pd <- position_dodge2(width = 0.3)

ggplot(
  dt19c_CIs,
  aes(
    x = `Target-Distractor vs. Distractor-Distractor`,
    group = search_type,
    y = mean,
    colour = search_type
  )
) +
  geom_point(size = 3, position = pd) +
  geom_line(position = pd) +
  geom_linerange(aes(ymin = lcl, ymax = ucl), position = pd)
