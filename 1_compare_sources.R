# Part 1: compare five sources
# Question: how many Pennsylvanians were sentenced to life as children,
# what has happened to them since, and do the sources agree?
#
# To run it: open this file in RStudio, choose Session > Set Working Directory >
# To Source File Location, then run it a few lines at a time.

# ---- 1. Set up --------------------------------------------------------------
source("helpers.R")   # packages, colors and chart style

# ---- 2. Load both tables ----------------------------------------------------
# Everything comes in as text, so the numbers look the way each source wrote them.
sources <- read_csv("data/five_sources.csv", col_types = cols(.default = "c"))
counts  <- read_csv("data/five_source_counts.csv",  col_types = cols(.default = "c"))

# ---- 3. Clean ---------------------------------------------------------------
# parse_number() pulls 100 out of "more than 100".
# is_exact remembers that "more than 100" was a minimum, not an exact count.
# An empty cell stays NA, which means the source didn't say. It isn't zero.
clean <- counts |>
  mutate(
    as_of    = as.Date(as_of_date),
    count    = parse_number(count_as_written),
    is_exact = if_else(is.na(count), NA, !grepl("[A-Za-z]", count_as_written))
  ) |>
  left_join(sources |> select(source_id, source), by = "source_id") |>
  select(source_id, source, as_of, measure, count, is_exact,
         count_as_written, who_gave_the_number, what_it_includes)

# ---- 4. Check the data entry ------------------------------------------------
# The script stops here if any of these checks fails.
stopifnot(
  nrow(clean) == 25,                                              # 5 sources x 5 measures
  !any(duplicated(clean[c("source_id", "measure")])),             # nothing entered twice
  !any(is.na(clean$as_of)),                                       # every row has a date
  all(is.na(clean$count) == is.na(clean$count_as_written))        # all text became a number
)

# How many numbers did each source leave out?
clean |>
  group_by(source) |>
  summarise(missing = sum(is.na(count))) |>
  print()

# ---- 5. Put the sources side by side ----------------------------------------
wide <- clean |>
  select(source_id, source, as_of, measure, count) |>
  pivot_wider(names_from = measure, values_from = count) |>
  arrange(as_of)

# ---- 6. Do each source's own numbers add up? --------------------------------
# Start with the total, then subtract the people who were resentenced and the
# people still waiting. Whoever is left over should have died before release.
wide <- wide |>
  mutate(
    left_over = total - resentenced - pending,
    adds_up   = left_over == died_before_release
  )

# Both Parole Board pages add up exactly: 7 left over in 2024 and 8 in 2026,
# the same as the deaths they report.
# The Howard Center page has 3 people left over and doesn't say who they are.
# PublicSource and the AP don't give a pending number, so they can't be checked.

# ---- 7. Who is inside "released"? -------------------------------------------
# Footnote 2 on both Parole Board pages (S4 and S5) says "released" includes
# people who died before release. released_alive takes them out.
# The other three sources don't say, so their numbers stay as written.
wide <- wide |>
  mutate(
    released_alive = if_else(source_id %in% c("S4", "S5"),
                             released - died_before_release,
                             released)
  )

# The footnotes give the answer directly (296 and 323), so check against them.
stopifnot(wide$released_alive[wide$source_id == "S4"] == 296,
          wide$released_alive[wide$source_id == "S5"] == 323)

# ---- 8. What share has been resentenced or released? ------------------------
# The AP share is a minimum, because the AP only says "more than 100".
wide <- wide |>
  mutate(
    share_resentenced = round(100 * resentenced / total, 1),
    share_released    = round(100 * released_alive / total, 1)
  )

print(as.data.frame(wide |> select(-source)))

# How far apart are the five totals?
range(wide$total)
max(wide$total) - min(wide$total)

# ---- 9. Chart ---------------------------------------------------------------
levels_in_order <- c("Total", "Resentenced", "Released")

plot_data <- wide |>
  select(source_id, as_of, Total = total, Resentenced = resentenced,
         Released = released_alive) |>
  pivot_longer(c(Total, Resentenced, Released),
               names_to = "group", values_to = "people") |>
  mutate(
    group = factor(group, levels = levels_in_order),
    # The AP's "more than 100" gets a plus sign, so it doesn't look exact.
    label = if_else(source_id == "S2" & group == "Resentenced",
                    paste0(people, "+"), as.character(people)),
    # Move each label just above or below its dot, wherever there is room.
    label_y = case_when(
      group == "Resentenced" & people > 400 ~ people - 30,
      group == "Released" & people < 100    ~ people - 28,
      TRUE                                  ~ people + 26
    ),
    # "100+" also moves left, so the line doesn't run through it.
    label_x = if_else(label == "100+", as_of - 45, as_of)
  )

latest <- wide |> filter(source_id == "S5")

chart <- ggplot(plot_data, aes(x = as_of, y = people, color = group)) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 2.8) +
  geom_text(aes(x = label_x, y = label_y, label = label), color = "#191919", size = 3.4) +
  scale_color_manual(values = c(Total = gray, Resentenced = navy, Released = rust)) +
  scale_x_date(breaks = as.Date(paste0(2016:2026, "-01-01")), date_labels = "%Y",
               expand = expansion(mult = c(0.04, 0.04))) +
  scale_y_continuous(limits = c(-30, 555), breaks = seq(0, 500, 100)) +
  labs(
    title = paste0("By March 2026, ", round(latest$share_resentenced),
                   "% had a new sentence and ", round(latest$share_released),
                   "% had been released"),
    subtitle = "People in Pennsylvania sentenced to life without parole as children, by source date",
    x = NULL, y = "Number of people", color = NULL,
    caption = paste0(
      "Sources: PublicSource (2016), Associated Press (2017), Howard Center (2019), ",
      "Pennsylvania Parole Board (2024, 2026).\n",
      "100+ means the source said \"more than 100\". For 2024 and 2026, released leaves out ",
      "people who died before release."
    )
  ) +
  chart_style +
  theme(legend.position = "top", legend.justification = "left")

chart

# ---- 10. Save ---------------------------------------------------------------
write_csv(clean, "results/clean_counts.csv", na = "")
write_csv(wide, "results/five_sources_compared.csv", na = "")
save_chart(chart, "five_sources.png")
