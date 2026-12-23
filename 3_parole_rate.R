# Part 3: test the parole rate
# Question: is the Parole Board more likely to say yes to this group than to
# everyone else, and has that changed?
#
# The state reports one running rate for the group: 64% granted as of March 2026.
# That single number hides a big change, so this script splits it into two periods.

source("helpers.R")

pa      <- read_csv("data/pa_snapshots.csv", show_col_types = FALSE) |> arrange(as_of)
overall <- read_csv("data/pa_board_overall.csv", show_col_types = FALSE)

# ---- 1. Count the yes and no decisions --------------------------------------
# The split is at November 30, 2019, because that is the earliest saved page.
# It wasn't picked by looking at the results.
first <- pa |> filter(as_of == as.Date("2019-11-30"))
last  <- pa |> filter(as_of == as.Date("2026-03-31"))

# The state's numbers are running totals, so later decisions = latest - earliest.
group <- tibble(
  who    = "This group",
  period = c("through 2019", "2020 and after"),
  yes    = c(first$granted, last$granted - first$granted),
  n      = c(first$granted + first$refused,
             (last$granted + last$refused) - (first$granted + first$refused))
)

# Some sources give a percent instead of a count, so turn those back into counts.
overall <- overall |>
  mutate(yes = if_else(is.na(granted), round(cases * percent_granted / 100), granted))

everyone <- overall |>
  filter(period != "check only") |>
  group_by(period) |>
  summarise(yes = sum(yes), n = sum(cases)) |>
  mutate(who = "Everyone")

# ---- 2. Rates with 95% confidence intervals ---------------------------------
rates <- bind_rows(group, everyone) |>
  rowwise() |>
  mutate(percent = 100 * yes / n,
         low     = 100 * prop.test(yes, n, correct = FALSE)$conf.int[1],
         high    = 100 * prop.test(yes, n, correct = FALSE)$conf.int[2]) |>
  ungroup()
print(as.data.frame(rates |> mutate(across(c(percent, low, high), \(x) round(x, 1)))))

get <- function(w, p) rates |> filter(who == w, period == p)
g1 <- get("This group", "through 2019"); g2 <- get("This group", "2020 and after")
e1 <- get("Everyone",   "through 2019"); e2 <- get("Everyone",   "2020 and after")

# ---- 3. Two-proportion tests ------------------------------------------------
# Null hypothesis each time: both have the same chance of a yes.
compare <- function(test, yes1, n1, yes2, n2) {
  t <- prop.test(c(yes1, yes2), c(n1, n2), correct = FALSE)
  tibble(test, difference = 100 * (yes1 / n1 - yes2 / n2),
         low = 100 * t$conf.int[1], high = 100 * t$conf.int[2],
         z = sign(yes1 / n1 - yes2 / n2) * sqrt(unname(t$statistic)), p_value = t$p.value)
}

# ---- 4. Did the group's rate fall by more than everyone's? ------------------
# This is a difference in differences: the group's drop minus everyone's drop.
# The standard error combines the uncertainty in all four rates.
drop_test <- function(test, a1, b1, a2, b2, c1, d1, c2, d2) {
  p  <- c(a1 / b1, a2 / b2, c1 / d1, c2 / d2)
  n  <- c(b1, b2, d1, d2)
  d  <- (p[1] - p[2]) - (p[3] - p[4])
  se <- sqrt(sum(p * (1 - p) / n))
  tibble(test, difference = 100 * d, low = 100 * (d - 1.96 * se), high = 100 * (d + 1.96 * se),
         z = d / se, p_value = 2 * pnorm(-abs(d / se)))
}

check <- overall |> filter(period == "check only")

tests <- bind_rows(
  compare("1. Through 2019: group minus everyone",        g1$yes, g1$n, e1$yes, e1$n),
  compare("2. 2020 and after: group minus everyone",      g2$yes, g2$n, e2$yes, e2$n),
  compare("3. Group: through 2019 minus after",           g1$yes, g1$n, g2$yes, g2$n),
  drop_test("4. Group's drop minus everyone's drop",
            g1$yes, g1$n, g2$yes, g2$n, e1$yes, e1$n, e2$yes, e2$n),
  # Checks: do the answers hold up if something is off?
  compare("Check 2 with the Board's testimony numbers",   g2$yes, g2$n, sum(check$yes), sum(check$cases)),
  # The tests assume every decision is separate, but someone who is refused can
  # come back later. As a rough check, pretend the group had half as many decisions.
  compare("Check 1 with half as many group decisions",    g1$yes / 2, g1$n / 2, e1$yes, e1$n),
  drop_test("Check 4 with half as many group decisions",
            g1$yes / 2, g1$n / 2, g2$yes / 2, g2$n / 2, e1$yes, e1$n, e2$yes, e2$n)
) |>
  mutate(across(c(difference, low, high), \(x) round(x, 1)), z = round(z, 2), p_value = signif(p_value, 2))
print(as.data.frame(tests))

# What it means:
# Test 1: early on, the group got a yes more often than everyone else.
# Test 2: since then, there's no clear difference. That doesn't prove the rates
#         are equal, because the interval still allows a gap of several points.
# Test 3: the group's own rate fell by about 23 points.
# Test 4: everyone's rate fell, but the group's fell by much more.
# None of these tests can say why.

# ---- 5. Chart ---------------------------------------------------------------
plot_data <- rates |>
  mutate(
    x     = if_else(period == "through 2019", 1, 2),
    # Nudge the 2020 dots apart, since the two rates nearly overlap.
    x     = x + case_when(x == 2 & who == "Everyone" ~ 0.012, x == 2 ~ -0.012, TRUE ~ 0),
    name  = case_when(who == "Everyone" ~ "Everyone",
                      x < 1.5 ~ "Sentenced to\nlife as children",
                      TRUE    ~ "Sentenced to life as children"),
    label = paste0(round(percent), "%  ", name),
    y     = percent + case_when(x > 1.5 & who == "Everyone" ~ 1.5, x > 1.5 ~ -1.5, TRUE ~ 0)
  )

parole_chart <- ggplot(plot_data, aes(x, percent, color = who)) +
  geom_line(aes(linewidth = who)) +
  geom_linerange(aes(ymin = low, ymax = high), linewidth = 3.4, alpha = 0.25) +
  geom_point(size = 3.4) +
  geom_text(aes(x = if_else(x < 1.5, 0.95, 2.05), y = y, label = label,
                hjust = if_else(x < 1.5, 1, 0)),
            size = 4, fontface = "bold", lineheight = 1.05) +
  scale_color_manual(values = c("This group" = rust, "Everyone" = gray)) +
  scale_linewidth_manual(values = c("This group" = 1.1, "Everyone" = 0.8)) +
  scale_x_continuous(limits = c(0.55, 2.95), breaks = c(1, 2), labels = c("Through 2019", "2020 and after")) +
  scale_y_continuous(limits = c(42, 79), breaks = seq(50, 70, 10), labels = \(x) paste0(x, "%")) +
  coord_cartesian(clip = "off") +
  labs(
    title    = "The group's early edge at the Parole Board is gone",
    subtitle = "Share of Pennsylvania parole decisions that were a yes",
    caption = paste0(
      "Shaded bars are 95% confidence intervals. The ones for \"Everyone\" are too narrow to see. The axis doesn't start at zero.\n",
      "Group: ", g1$n, " decisions through November 2019, ", g2$n, " after. Everyone: 2017-18 and 2019, then 2020 to 2024.\n",
      "Sources: Pennsylvania Parole Board, Prison Policy Initiative, Pennsylvania House Appropriations Committee."
    )
  ) +
  chart_style +
  theme(axis.text.x = element_text(color = ink, size = 12))

parole_chart

# ---- 6. Save ----------------------------------------------------------------
write_csv(rates |> mutate(across(c(percent, low, high), \(x) round(x, 1))), "results/parole_rates.csv")
write_csv(tests, "results/parole_rate_tests.csv")
save_chart(parole_chart, "parole_rate.png")
