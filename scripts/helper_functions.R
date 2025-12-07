loadPKGs <- function(
  pkgs,
  install_deps = TRUE,
  repo = "https://cran.rstudio.com"
) {
  for (pkg in pkgs) {
    if (pkg %in% rownames(installed.packages()) == FALSE) {
      install.packages(pkg, dependencies = install_deps, repos = repo)
    }
    if (pkg %in% rownames(.packages()) == FALSE) {
      library(pkg, character.only = TRUE)
    }
  }
}

# Bootstrap confidence interval around parameter of interest
# Default is mean, but can be any function which accepts a vector
# and returns a scalar
bootCI <- function(param = mean, vals, reps = 1e4, prob = 0.95) {
  boots <- numeric(reps)
  for (i in 1:reps) {
    s <- sample(vals, replace = TRUE)
    boots[i] <- param(s)
  }

  tail_w <- (1 - prob) / 2
  bounds <- quantile(boots, c(tail_w, 1 - tail_w), names = FALSE)

  out <- list(param(boots), bounds[1], bounds[2])
  names(out) <- c(deparse(substitute(param)), "lcl", "ucl")
}

# cumulative accuracy function
# Sorts and bins RTs, then computes accuracy within each bin
# also returns num rts
# Note: bw is bin width in ms
caf <- function(rt, acc, bw = 50) {
  df <- data.frame(rt = rt, acc = acc)
  df$bin <- ceiling(df$rt / bw) * bw

  out <- do.call(
    data.frame,
    aggregate(
      acc ~ bin,
      data = df,
      FUN = function(x) c(acc = mean(x, na.rm = TRUE), count = length(x))
    )
  )
  colnames(out) <- c("bin", "mean", "count")
}

# Sets contrast of provided effect to 1/2 helmert (i.e., estimates difference between factor levels)
# Only useful for factors w/ two levels
halfhelmert_contrasts <- function(...) {
  contr.helmert(...) * .5
}

# I really can't believe R doesn't have this natively
the_mode <- function(x) {
  ux <- unique(x)
  ux[which.max(tabulate(match(x, ux)))]
}
