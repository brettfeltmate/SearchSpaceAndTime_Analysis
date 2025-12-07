#
# Condition descriptives (mean, CI) for colour search, 2019
#

# Setup
if (!require('here')) install.packages('here'); library('here')
source(file=here('scripts','setup.R'))
load(file=here('data/proc/omnibus', 'cleaned_data.RData'))
dtc <- dt[stimulus_type == 'COLOUR']
rm(dt)


#
# Compute d'
#

# Tally response outcomes
dtc_tally <- dtc[
	# First tally up outcomes as-is
	, .(HIT=sum(outcome=='HIT'), MISS=sum(outcome=='MISS'), FA=sum(outcome=='FA'), CR=sum(outcome=='CR'))
	, by = .(participant, search_type, year, target_distractor, distractor_distractor)
]

# Compute hit & FA rates, applying log-linear adjustment to account for low FA counts (ala Hautus 1995)
dtc_rates <- dtc_tally[
	,  .(hit_rate = (HIT + 0.5) / (HIT + MISS + 1), fa_rate = (FA + 0.5) / (FA + CR + 1))
  , by = .(participant, search_type, year, target_distractor, distractor_distractor)
]

# From rates, compute dprime
dtc_dp <- dtc_rates[
	, .(dprime = qnorm(hit_rate) - qnorm(fa_rate))
  , by = .(participant, search_type, year, target_distractor, distractor_distractor)
]
#save(dtc_dp, file=here('data/proc/omnibus', 'dtc_dp.RData'))



# Bootstrap 95% CIs of dprime
dtc_CIs <- dtc_dp[
	, desc_ci(dprime[year=='2019'], dprime[year=='2020'], dprime[year=='2021'])
  , by = .(search_type, target_distractor, distractor_distractor)
]

dtc_cors <- dtc_dp[
	, .(r = cor(dprime[search_type=="SPATIAL"], dprime[search_type=='TEMPORAL']))
	, by = .(target_distractor, distractor_distractor)
]
#save(dtc_cors, file=here('data/proc/omnibus', 'dtc_cors.RData'))

dtc_CIs[
	, `Target-Distractor vs. Distractor-Distractor`:=factor(
		paste(target_distractor, distractor_distractor),
		levels = c("LOW HIGH", "LOW LOW", "HIGH HIGH", "HIGH LOW")
)]
#save(dtc_CIs, file=here('data/proc/omnibus', 'dtc_CIs.RData'))

pd <- position_dodge2(width=0.3)

ggplot(
	dtc_CIs,
	aes(x = `Target-Distractor vs. Distractor-Distractor`, group = search_type, y = mean, colour = search_type)
	) +
	geom_point(size=3, position = pd) +
	geom_line(position = pd) +
	geom_linerange( aes(ymin = lcl, ymax = ucl), position = pd )


