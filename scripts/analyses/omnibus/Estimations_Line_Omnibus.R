#
# Estimate effects of similarity factors in colour search, 2019
#

# Setup
if (!require('here')) install.packages('here'); library('here')
source(file=here('scripts','setup.R'))
load(file=here('data/proc/omnibus',"dtl_dp.RData"))

# Target-distractor similarity (high - low)
TD <- dtl_dp[
	# Get diff score,
	, .(diff = dprime[target_distractor == "HIGH"] - dprime[target_distractor == 'LOW'])
	, by = .(participant, search_type, year)
][
  , desc_ci(diff[year=='2019'], diff[year=='2020'], diff[year=='2021'])
  , by = search_type
]
TD$eff <- "Target-Distractor"
TD$r <- dtl_dp[
	, .(r = cor(dprime[target_distractor=="LOW"], dprime[target_distractor=='HIGH']))
	, by = search_type]$r

# Distractor-distractor similarity (high - low)
DD <- dtl_dp[
	# Get diff score,
	, .(diff = dprime[distractor_distractor == "LOW"] - dprime[distractor_distractor == 'HIGH'])
	, by = .(participant, search_type, year)
][
  , desc_ci(diff[year=='2019'], diff[year=='2020'], diff[year=='2021'])
  , by = search_type
]
DD$eff <- "Distractor-Distractor"
DD$r <- dtl_dp[
	, .(r = cor(dprime[distractor_distractor=="LOW"], dprime[distractor_distractor=='HIGH']))
	, by = search_type]$r

DDxTD <- dtl_dp[
	# Get diff score,
	, .(diff = dprime[distractor_distractor == "LOW"] - dprime[distractor_distractor == 'HIGH'])
	, by = .(participant, search_type, target_distractor, year)
][
  , diff:=diff[target_distractor=='HIGH'] - diff[target_distractor=="LOW"]
  , by = .(participant, search_type, year)
][
  , desc_ci(diff[year=='2019'], diff[year=='2020'], diff[year=='2021'])
  , by = search_type
]
DDxTD$eff <- "Interaction"
DDxTD$r <- dtl_dp[
	# Get diff score,
	, .(diff = dprime[distractor_distractor == "LOW"] - dprime[distractor_distractor == 'HIGH'])
	, by = .(participant, search_type, target_distractor)
][
  , .(r = cor(diff[target_distractor=='HIGH'], diff[target_distractor=="LOW"]))
  , by = search_type
]$r

dtl_effs <- rbindlist(list(TD, DD, DDxTD))
setcolorder(dtl_effs, c("eff", 'search_type', 'mean', 'lcl', 'ucl', 'r'))
dtl_effs[, eff:=factor(eff, levels = c("Interaction", "Distractor-Distractor", "Target-Distractor"))]
#save(dtl_effs, file=here('data/proc/omnibus', 'dtl_effs.RData'))




pd <- position_dodge2(width=0.3)

ggplot(
	dtl_effs,
	aes(x = mean, y = eff, colour = search_type)
	) +
	geom_point(size=3, position = pd) +
	geom_line(position = pd) +
	geom_linerange( aes(xmin = lcl, xmax = ucl), position = pd ) +
	xlab("Effect on D' (mean + 95% CI)") +
	ylab(NULL) +
	theme_modern(20) +
	scale_color_bluebrown()





