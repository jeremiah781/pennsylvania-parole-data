# Part 2: follow one source over time
# Question: how fast are people being resentenced and released, and why does
# the state's total keep changing?
#
# Part 1 mixes five sources that count differently. This part uses one source,
# the Pennsylvania Parole Board, read from 16 saved copies of the same page.

source("helpers.R")

# ---- 1. Load ----------------------------------------------------------------
pa <- read_csv("data/pa_snapshots.csv", show_col_types = FALSE) |>
  arrange(as_of)

# ---- 2. Check the state's own arithmetic ------------------------------------
pa <- pa |>
  mutate(
    # Everyone should fit in one of three groups: resentenced, still waiting,
    # or died before release.
    adds_up = resentenced + pending + died_before_release == total,
    # "Released" includes people who died before release, so take them out.
    released_alive = released - died_before_release,
    # From 2023 on, the state's footnote gives that number too, so compare them.
    footnote_matches = released_alive == footnote_released
  )

stopifnot(all(pa$adds_up))              # true on all 16 pages
pa |> filter(!footnote_matches) |> select(as_of, released, died_before_release,
                                          released_alive, footnote_released) |> print()
# One page has a mistake: June 2024 lists 306 released, but its footnote
# (298 released + 7 deaths) adds up to 305.

# The pages before 2023 don't say whether "released" includes deaths, but it
# almost certainly did. In August 2022 the page said 281 released. If that had
# left out deaths, the number would have dropped to 279 by February 2023, and
# people can't be un-released.
pa |> filter(as_of %in% as.Date(c("2022-08-31", "2023-02-28"))) |>
  select(as_of, released, died_before_release, released_alive) |> print()

# ---- 3. When did the total change? ------------------------------------------
pa |> filter(total != lag(total, default = 0)) |> select(as_of, total, notes) |> print()

# ---- 4. How fast are things moving? -----------------------------------------
# The numbers are running totals, so subtract one date from the next to see what
# happened in between. These dates split the time into four periods of one to
# two years each.
cuts <- as.Date(c("2019-11-30", "2021-03-31", "2022-07-31", "2024-03-31", "2026-03-31"))

periods <- pa |>
  filter(as_of %in% cuts) |>
  mutate(
    from             = lag(as_of),
    to               = as_of,
    years            = as.numeric(as_of - lag(as_of)) / 365.25,
    new_resentenced  = resentenced - lag(resentenced),
    new_released     = released_alive - lag(released_alive),
    released_per_year = round(new_released / years, 1),
    still_waiting    = pending
  ) |>
  filter(!is.na(from)) |>
  select(from, to, years, new_resentenced, new_released, released_per_year, still_waiting) |>
  mutate(years = round(years, 2))

print(as.data.frame(periods))

# There is no regression line here because each number includes all the ones
# before it, so the points aren't independent. A regression would give a very
# small p-value that means nothing.

# ---- 5. Chart: the full timeline --------------------------------------------
# Hollow dots are the three news sources from Part 1. Solid dots are the state's
# own numbers.
news <- read_csv("results/five_sources_compared.csv", show_col_types = FALSE) |>
  filter(source_id %in% c("S1", "S2", "S3")) |>
  select(as_of, total, resentenced, released_alive) |>
  mutate(from = "News")

plot_data <- pa |>
  select(as_of, total, resentenced, released_alive) |>
  mutate(from = "State") |>
  bind_rows(news) |>
  pivot_longer(c(total, resentenced, released_alive), names_to = "group", values_to = "people") |>
  mutate(group = factor(group, levels = c("total", "resentenced", "released_alive"),
                        labels = c("Total", "Resentenced", "Released")))

# Name each line at its right end, with the latest number.
ends <- plot_data |>
  filter(as_of == max(as_of)) |>
  mutate(label = paste(people, c("total", "resentenced", "released")),
         y     = people + c(14, -14, 0))

# Add the starting numbers, so the reader can see how far things moved.
starts <- plot_data |>
  filter(as_of == as.Date("2016-12-19"), group != "Total") |>
  mutate(y = people + c(26, -28))

timeline <- ggplot(plot_data, aes(as_of, people, color = group)) +
  geom_line(aes(linewidth = group)) +
  geom_point(aes(shape = from), size = 2, fill = "white", stroke = 0.8) +
  geom_text(data = ends, aes(x = as_of + 60, y = y, label = label), hjust = 0, size = 3.9,
            fontface = "bold") +
  geom_text(data = starts, aes(x = as_of - 30, y = y, label = people), size = 3.7) +
  annotate("text", x = as.Date("2022-01-01"), y = 178, hjust = 0, vjust = 1, size = 3.5,
           color = "#555555", lineheight = 1.1,
           label = "Releases slowed from about 29 a year\nto about 13 a year since mid-2022") +
  annotate("segment", x = as.Date("2023-09-01"), xend = as.Date("2023-09-01"), y = 190, yend = 272,
           color = "#9a9a9a", linewidth = 0.4) +
  scale_color_manual(values = c(Total = "#8c8c8c", Resentenced = navy, Released = rust)) +
  scale_linewidth_manual(values = c(Total = 0.5, Resentenced = 1, Released = 1)) +
  scale_shape_manual(values = c(News = 21, State = 16)) +
  scale_x_date(breaks = as.Date(paste0(seq(2017, 2025, 2), "-01-01")), date_labels = "%Y",
               limits = as.Date(c("2016-10-01", "2028-06-01"))) +
  scale_y_continuous(limits = c(-32, 560), breaks = seq(0, 500, 100)) +
  coord_cartesian(clip = "off") +   # let labels run into the margin
  labs(
    title    = "Almost everyone has a new sentence. Far fewer have gotten out.",
    subtitle = "People in Pennsylvania sentenced to life without parole as children, December 2016 to March 2026",
    caption = paste0(
      "Solid dots: Pennsylvania Parole Board, 16 dates. Hollow dots: PublicSource, Associated Press and Howard Center.\n",
      "Released leaves out people who died before release on the state's dates. The 2017 count of new sentences is a minimum."
    )
  ) +
  chart_style

timeline

# ---- 6. Save ----------------------------------------------------------------
write_csv(pa |> select(as_of, total, resentenced, pending, died_before_release, released,
                       released_alive, footnote_released, footnote_matches),
          "results/timeline.csv", na = "")
write_csv(periods, "results/timeline_periods.csv")
save_chart(timeline, "timeline.png")
