# Runs the whole project in order.
for (script in c("1_compare_sources.R", "2_state_timeline.R", "3_parole_rate.R", "4_michigan.R")) {
  message("Running ", script)
  source(script)
}
