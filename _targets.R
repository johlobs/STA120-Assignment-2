library(targets)
library(tarchetypes)
library(tidyverse)

tar_source()

tar_option_set(
  format = "qs",
  packages = c("scales","ggplot2", "hexbin", "dplyr", "targets")
)

# PARAMETERS 
set.seed(2025)
num_days <- 10         # simulated days 
clients_per_day <- 40      # 40 clients per day
opening_time <- 9          # start of arrival window (hours)
closing_time <- 16         # end of arrival window (hours)
work_rate <- 6             # rate parameter for Exp(work - shift)
work_shift <- 0.1          # shift for work amounts: W = 0.1 + Exp(rate)

list(
  # Run full simulation for all setups
  tar_target(sim_all, run_all_setups_paired(num_days = num_days, 
    clients_per_day = clients_per_day, 
    start = opening_time, 
    end = closing_time, 
    work_rate = work_rate, 
    work_shift = work_shift))

    # PRODUCE TABLE AND PRINT COMPARISON PLOTS 
    #presentation_table <- summary_table(sim_all) # Build and print the presentation table 
#View(presentation_table)

# Produce the 3-panel comparison blue density
#make_comparison_plots(sim_all, estetic = "blue")

# Produce the 3-panel comparison hexagon
#make_comparison_plots(sim_all, "hex")

)


