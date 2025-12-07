#
# Condition descriptives (mean, CI) for line search, 2020
#

# Setup
if (!require('here')) install.packages('here'); library('here')
source(file=here('scripts','setup.R'))
load(file=here('data/proc/omnibus', 'cleaned_data.RData'))
dt20l <- dt[year=='2020' & stimulus_type == 'LINE']
rm(dt)


#
# Compute d'
#

# Tally response outcomes
dt20l_tally <- dt20l[
	# First tally up outcomes as-is
	, .(HIT=sum(outcome=='HIT'), MISS=sum(outcome=='MISS'), FA=sum(outcome=='FA'), CR=sum(outcome=='CR'))
	, by = .(participant, search_type, target_distractor, distractor_distractor)
]

# Compute hit & FA rates, applying log-linear adjustment to account for low FA counts (ala Hautus 1995)
dt20l_rates <- dt20l_tally[
	,  .(hit_rate = (HIT + 0.5) / (HIT + MISS + 1), fa_rate = (FA + 0.5) / (FA + CR + 1))
  , by = .(participant, search_type, target_distractor, distractor_distractor)
]

# From rates, compute dprime
dt20l_dp <- dt20l_rates[
	, .(dprime = qnorm(hit_rate) - qnorm(fa_rate))
  , by = .(participant, search_type, target_distractor, distractor_distractor)
]
#save(dt20l_dp, file=here('data/proc/2020', 'dt20l_dp.RData'))



# Bootstrap 95% CIs of dprime
dt20l_CIs <- dt20l_dp[
	, bootCI(dprime)
  , by = .(search_type, target_distractor, distractor_distractor)
]

dt20l_cors <- dt20l_dp[
	, .(r = cor(dprime[search_type=="SPATIAL"], dprime[search_type=='TEMPORAL']))
	, by = .(target_distractor, distractor_distractor)
]
#save(dt20l_cors, file=here('data/proc', 'dt20l_cors.RData'))

dt20l_CIs[
	, `Target-Distractor vs. Distractor-Distractor`:=factor(
		paste(target_distractor, distractor_distractor),
		levels = c("LOW HIGH", "LOW LOW", "HIGH HIGH", "HIGH LOW")
)]
#save(dt20l_CIs, file=here('data/proc/2020', 'dt20l_CIs.RData'))

pd <- position_dodge2(width=0.3)

ggplot(
	dt20l_CIs,
	aes(x = `Target-Distractor vs. Distractor-Distractor`, group = search_type, y = mean, colour = search_type)
	) +
	geom_point(size=3, position = pd) +
	geom_line(position = pd) +
	geom_linerange( aes(ymin = lcl, ymax = ucl), position = pd )


