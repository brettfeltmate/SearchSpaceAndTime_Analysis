rm(list = ls())
set.seed(42)
source(here("scripts", "helper_functions.R"))
project_libs <- c(
  "readr",
  "data.table",
  "ggplot2",
  "emmeans",
  "see",
  "ggthemes"
)
loadPKGs(project_libs)
rm(project_libs)

# Preset theme for all plots
plot_theme <- ggthemes::theme_hc(base_size = 16, style = "darkunica")
plot_theme <- plot_theme +
  theme(
    plot.title = element_text(color = "white"),
    axis.text = element_text(color = "white"),
    axis.title.x = element_text(color = "white"),
    axis.title.y = element_text(color = "white", angle = 90),
    axis.line = element_line(color = "white"),
    axis.ticks = element_line(color = "white"),
    panel.grid.major.y = element_line(color = "#959595"),
    strip.text = element_text(color = "white"),
    strip.background = element_rect(fill = "#454548")
  )
ggplot2::theme_set(plot_theme)
options(
  ggplot2.discrete.color = ggthemes::scale_color_hc(palette = "darkunica")
)
options(ggplot2.discrete.fill = ggthemes::scale_fill_hc(palette = "darkunica"))
