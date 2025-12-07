if (!require('here')) install.packages('here'); library('here')
source(file=here('scripts','setup.R'))
fs <- list.files(here('data/proc/omnibus'), pattern = '.RData', full.names = TRUE)
for (f in fs) load(f)
rm(fs);rm(f)

