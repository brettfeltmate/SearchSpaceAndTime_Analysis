#
# Condition descriptives (mean, CI) for colour search, 2020
#

# Setup
if (!require('here')) install.packages('here'); library('here')
source(file=here('scripts','setup.R'))
load(file=here('data/proc/omnibus', 'cleaned_data.RData'))
dt20c <- dt[year=='2020' & stimulus_type == 'COLOUR']
rm(dt)


#
# Compute d'
#

# Tally response outcomes
dt20c_tally <- dt20c[
	# First tally up outcomes as-is
	, .(HIT=sum(outcome=='HIT'), MISS=sum(outcome=='MISS'), FA=sum(outcome=='FA'), CR=sum(outcome=='CR'))
	, by = .(participant, search_type, target_distractor, distractor_distractor)
]

# Compute hit & FA rates, applying log-linear adjustment to account for low FA counts (ala Hautus 1995)
dt20c_rates <- dt20c_tally[
	,  .(hit_rate = (HIT + 0.5) / (HIT + MISS + 1), fa_rate = (FA + 0.5) / (FA + CR + 1))
  , by = .(participant, search_type, target_distractor, distractor_distractor)
]

# From rates, compute dprime
dt20c_dp <- dt20c_rates[
	, .(dprime = qnorm(hit_rate) - qnorm(fa_rate))
  , by = .(participant, search_type, target_distractor, distractor_distractor)
]
#save(dt20c_dp, file=here('data/proc', 'dt20c_dp.RData'))



# Bootstrap 95% CIs of dprime
dt20c_CIs <- dt20c_dp[
	, bootCI(dprime)
  , by = .(search_type, target_distractor, distractor_distractor)
]

dt20c_cors <- dt20c_dp[
	, .(r = cor(dprime[search_type=="SPATIAL"], dprime[search_type=='TEMPORAL']))
	, by = .(target_distractor, distractor_distractor)
]
#save(dt20c_cors, file=here('data/proc/2020', 'dt20c_cors.RData'))

dt20c_CIs[
	, `Target-Distractor vs. Distractor-Distractor`:=factor(
		paste(target_distractor, distractor_distractor),
		levels = c("LOW HIGH", "LOW LOW", "HIGH HIGH", "HIGH LOW")
)]
#save(dt20c_CIs, file=here('data/proc/2020', 'dt20c_CIs.RData'))

pd <- position_dodge2(width=0.3)

ggplot(
	dt20c_CIs,
	aes(x = `Target-Distractor vs. Distractor-Distractor`, group = search_type, y = mean, colour = search_type)
	) +
	geom_point(size=3, position = pd) +
	geom_line(position = pd) +
	geom_linerange( aes(ymin = lcl, ymax = ucl), position = pd )


