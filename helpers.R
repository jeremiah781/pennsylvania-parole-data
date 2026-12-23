# Shared by all four scripts: packages, colors and one chart style.
# Run the next line once, without the # in front, to install the packages.
# install.packages(c("dplyr", "readr", "tidyr", "ggplot2"))

library(dplyr)    # works with tables
library(readr)    # reads and writes CSV files
library(tidyr)    # turns rows into columns and back
library(ggplot2)  # draws charts

# Rust always marks Pennsylvania's people sentenced to life as children.
# Everything else is navy or gray.
rust <- "#b5451b"; navy <- "#1c5a96"; gray <- "#7d7d7d"; ink <- "#222222"

chart_style <- theme_minimal(base_size = 12) +
  theme(
    legend.position       = "none",      # lines are named directly on the chart
    plot.title            = element_text(face = "bold", size = 15, color = ink),
    plot.title.position   = "plot",
    plot.subtitle         = element_text(color = "#555555", size = 11.5, margin = margin(b = 14)),
    plot.caption          = element_text(hjust = 0, color = "#777777", size = 8.5,
                                         lineheight = 1.15, margin = margin(t = 12)),
    plot.caption.position = "plot",
    plot.margin           = margin(16, 18, 12, 16),
    axis.text             = element_text(color = "#777777", size = 10.5),
    axis.title            = element_blank(),
    panel.grid.minor      = element_blank(),
    panel.grid.major.x    = element_blank(),
    panel.grid.major.y    = element_line(color = "#ececec", linewidth = 0.4)
  )

save_chart <- function(chart, file) {
  ggsave(file.path("charts", file), chart, width = 8, height = 5, dpi = 200, bg = "white")
}
