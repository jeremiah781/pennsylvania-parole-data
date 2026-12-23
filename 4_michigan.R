# Part 4: compare Pennsylvania with Michigan
# Question: did the two states with the most people in this group move at the
# same speed?

source("helpers.R")

mi     <- read_csv("data/michigan_counts.csv", show_col_types = FALSE)
pa     <- read_csv("results/timeline.csv", show_col_types = FALSE)
early  <- read_csv("results/five_sources_compared.csv", show_col_types = FALSE)

# ---- 1. Match the dates -----------------------------------------------------
# Michigan has no single page like Pennsylvania's, so its counts come from news
# stories and state reports. Pair each one with the closest Pennsylvania count.
pa_all <- bind_rows(
  early |> filter(source_id %in% c("S1", "S2")) |> select(as_of, total, resentenced, released_alive),
  pa |> select(as_of, total, resentenced, released_alive)
)

pairs <- tibble(
  when    = c("Dec 2016", "Mid 2017", "Aug 2021", "Mar 2024"),
  pa_date = as.Date(c("2016-12-19", "2017-07-31", "2021-08-31", "2024-03-31")),
  mi_date = as.Date(c("2016-12-17", "2017-08-31", "2021-08-08", "2024-03-06"))
)

# The 2021 Michigan story gives no total, so use 363, the number in the stories
# before it. Using 375 instead (its 258 resentenced plus 117 waiting) lowers
# Michigan's 2021 share by about one point.
mi <- mi |> mutate(total_used = if_else(is.na(total), 363, total))

both <- pairs |>
  left_join(pa_all, by = c("pa_date" = "as_of")) |>
  rename(pa_total = total, pa_resentenced = resentenced, pa_released = released_alive) |>
  left_join(mi |> select(as_of, mi_total = total_used, mi_resentenced = resentenced,
                         mi_released = released), by = c("mi_date" = "as_of")) |>
  mutate(
    pa_pct_resentenced = round(100 * pa_resentenced / pa_total, 1),
    mi_pct_resentenced = round(100 * mi_resentenced / mi_total, 1),
    pa_pct_released    = round(100 * pa_released / pa_total, 1),
    mi_pct_released    = round(100 * mi_released / mi_total, 1),
    gap_released       = round(pa_pct_released - mi_pct_released, 1)
  )
print(as.data.frame(both |> select(when, starts_with("pa_pct"), starts_with("mi_pct"), gap_released)))

# How much does the choice of Michigan total matter in 2021?
round(100 * 142 / c(363, 375), 1)

# Who is still waiting for a new sentence in early 2026?
c(Pennsylvania = round(100 * 14 / 523, 1), Michigan = round(100 * 8 / 365, 1))

# There is no significance test here because these numbers count everyone in each
# state's group. They aren't samples, so there is no sampling error to test. Any
# doubt comes from how the sources count.

# ---- 2. Chart ---------------------------------------------------------------
plot_data <- bind_rows(
  both |> transmute(when, date = pa_date, state = "Pennsylvania", pct = pa_pct_released),
  both |> transmute(when, date = mi_date, state = "Michigan",     pct = mi_pct_released)
) |>
  mutate(last  = when == "Mar 2024",
         label = if_else(last, paste0(round(pct), "%  ", state), paste0(round(pct), "%")),
         y     = case_when(last ~ pct, state == "Pennsylvania" ~ pct + 3.6, TRUE ~ pct - 3.8))

mi_chart <- ggplot(plot_data, aes(date, pct, color = state)) +
  geom_line(aes(linewidth = state)) +
  geom_point(size = 2.8) +
  geom_text(aes(x = if_else(last, date + 60, date), y = y, label = label,
                hjust = case_when(last ~ 0, when == "Dec 2016" ~ 0.85, TRUE ~ 0.5)), size = 4, fontface = "bold") +
  annotate("text", x = as.Date("2017-10-01"), y = 45, hjust = 0, vjust = 0, size = 3.5,
           color = "#555555", lineheight = 1.1,
           label = "The gap has been about 10 points\nat every date since mid-2017") +
  scale_color_manual(values = c(Pennsylvania = rust, Michigan = gray)) +
  scale_linewidth_manual(values = c(Pennsylvania = 1.1, Michigan = 0.8)) +
  scale_x_date(breaks = as.Date(paste0(2017:2024, "-01-01")), date_labels = "%Y",
               limits = as.Date(c("2016-10-01", "2026-03-15"))) +
  scale_y_continuous(limits = c(-6, 62), breaks = seq(0, 60, 20), labels = \(x) paste0(x, "%")) +
  coord_cartesian(clip = "off") +
  labs(
    title    = "Pennsylvania released people sooner, and Michigan hasn't caught up",
    subtitle = "Share of people sentenced to life without parole as children who had been released",
    caption = paste0(
      "Dates are matched as closely as the sources allow, within about a month. Sources: PublicSource, Associated Press and\n",
      "Pennsylvania Parole Board; Michigan Radio, Michigan Public, WOOD TV and Michigan State Appellate Defender Office."
    )
  ) +
  chart_style

mi_chart

# ---- 3. Save ----------------------------------------------------------------
write_csv(both, "results/states_compared.csv", na = "")
save_chart(mi_chart, "michigan.png")
