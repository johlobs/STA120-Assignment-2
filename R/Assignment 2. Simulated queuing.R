library(scales)
library(ggplot2)
library(hexbin)
library(dplyr)

setwd(tcltk::tk_choose.dir(caption = "Select your project folder"))
dir.create("output", showWarnings = FALSE)

# -------------------------
# PARAMETERS 
# -------------------------
set.seed(2025)
num_days <- 10000          # simulated days 
clients_per_day <- 40      # 40 clients per day
opening_time <- 9          # start of arrival window (hours)
closing_time <- 16         # end of arrival window (hours)
work_rate <- 6             # rate parameter for Exp(work - shift)
work_shift <- 0.1          # shift for work amounts: W = 0.1 + Exp(rate)

# -------------------------
# RANDOM GENERATORS
# -------------------------

# Generate n uniform arrival times in [start, end]. 
arrival_generator <- function(n, start = opening_time, end = closing_time) {
  arrivals <- runif(n = n, min = start, max = end)
  return(arrivals) # Returns numeric vector.
}

# Generate n shifted-exponential work amounts: W = shift + Exp(rate). 
workloads_generator <- function(n, rate = work_rate, shift = work_shift) {
  wa <- rexp(n, rate = rate) + shift
  return(wa) # Returns numeric vector.
}

# Convert work amounts (units) to service times (hours) given server_speed (units/hour).
service_times_from_work <- function(work_amounts, server_speed) {
  st <- work_amounts / server_speed
  return(st) # Returns numeric vector of service_times = work_amounts / server_speed
}

# -------------------------
# ARRIVALS DATAFRAME CREATION
# -------------------------

generate_arrivals_df <- function(n_clients, start = opening_time, end = closing_time) {
  df <- tibble(
    client_id = seq_len(n_clients),
    arrival_time = arrival_generator(n_clients, start, end)
  ) %>% arrange(arrival_time) # dplyr function 
  return(df) # Returns tibble with columns client_id, arrival_time.
}

# -------------------------
# SCHEDULING: SINGLE-SERVER FIFO (first in first out)
# -------------------------

simulate_single_server_queue <- function(arrival_df, service_times) {
  n_clients <- nrow(arrival_df) # Number of clients
  if (length(service_times) != n_clients) stop("service_times must match clients")
  service_start <- numeric(n_clients)
  service_end <- numeric(n_clients)
  wait <- numeric(n_clients)
  last_end <- 0
  
  # FIFO logic: each client starts when both they have arrived and server is free
  for (i in seq_len(n_clients)) { # Loop over each client 
    service_start[i] <- max(arrival_df$arrival_time[i], last_end) # Service start when arriving or last costumer is done
    service_end[i]   <- service_start[i] + service_times[i] # Start time + the service duration for that client 
    wait[i]          <- service_start[i] - arrival_df$arrival_time[i] # Service start minus arrival time (zero if server was idle on arrival).
    last_end <- service_end[i] # Update last_end so the next client can get served when it's free.
  }
  # Add four new columns to arrival_df
  out_df <- arrival_df %>% 
    mutate(
      service_time = service_times,
      service_start = service_start,
      service_end = service_end,
      wait = wait
    )
  return(out_df) # Returns arrival_df with service_time, service_start, service_end, wait.
}

# -------------------------
# SCHEDULING: MULTI-SERVER (LEAST-REMAINING-WORK CHOICE)
# -------------------------

simulate_multi_server_queue <- function(arrival_df, work_amounts, server_speeds) {
  n_clients <- nrow(arrival_df) # Number of clients
  k <- length(server_speeds) # Number of servers
  
  # server_end: next-free time for each server
  server_end <- rep(0, k) # initialized to 0 (all servers free at time 0)
  
  # allocate numeric vectors to hold per-client results (pre-allocation for speed)
  service_start <- numeric(n_clients) # when each client's service begins
  service_end <- numeric(n_clients) # when each client's service ends
  wait <- numeric(n_clients) # waiting time in queue for each client
  assigned_server <- integer(n_clients) # which server each client is assigned to (indices 1..k)
  service_time <- numeric(n_clients) # service duration (hours) for each client on assigned server
  
  # Loop over clients 
  for (i in seq_len(n_clients)) {
    time_arrival <- arrival_df$arrival_time[i] # arrival time of client i
    remaining_work_units <- pmax(0, server_end - time_arrival) * server_speeds # At arrival time on each server
    chosen <- which.min(remaining_work_units)  # pick server with least remaining work
    assigned_server[i] <- chosen
    servicetime <- work_amounts[i] / server_speeds[chosen] # for client i on the chosen server (work units / server speed)
    service_time[i] <- servicetime
    service_start[i] <- max(time_arrival, server_end[chosen]) # When the client arrives or when chosen server becomes free, whichever is later
    service_end[i] <- service_start[i] + servicetime # service end is start + service duration
    wait[i] <- service_start[i] - time_arrival # waiting time = start minus arrival (zero if server free at arrival)
    server_end[chosen] <- service_end[i] # Update the chosen server's next-free time to this client's service_end
  }
  # Attach the computed columns to the original arrival tibble and return it
  out_df <- arrival_df %>%
    mutate(
      work = work_amounts,
      server = assigned_server,
      service_time = service_time,
      service_start = service_start,
      service_end = service_end,
      wait = wait
    )
  return(out_df) # Returns tibble
}

# -------------------------
# SIMULATE SINGLE DAY
# -------------------------

# Compose arrivals + work generation + scheduling. server_speeds determines single vs multi-server.
simulate_one_day <- function(n_clients = clients_per_day,
                             start = opening_time,
                             end = closing_time,
                             work_rate = work_rate,
                             work_shift = work_shift,
                             server_speeds) {
  arrivals_df <- generate_arrivals_df(n_clients, start, end) # generate and sort arrivals
  work_amounts <- workloads_generator(n_clients, work_rate, work_shift) # generate workload for clients
  if (length(server_speeds) == 1) { # Single server, length 1
    # single-server: convert work -> service times using speed
    service_times <- service_times_from_work(work_amounts, server_speeds) # service_times = work_amounts / server_speed
    out <- simulate_single_server_queue(arrivals_df, service_times) %>%
      mutate(work = work_amounts, server = 1L) %>%
      dplyr::select(client_id, arrival_time, work, server, service_time, service_start, service_end, wait)
  } else { # Double server, length 2
    # multi-server scheduling (choice rule implemented)
    out <- simulate_multi_server_queue(arrivals_df, work_amounts, server_speeds) %>%
      dplyr::select(client_id, arrival_time, work, server, service_time, service_start, service_end, wait)
  }
  return(out) # Returns client-level tibble for the simulated day.
}

# -------------------------
# COMPUTE PER-DAY METRICS (ESTIMANDS)
# -------------------------

# Total work, average service time, and total overtime for servers
compute_day_metrics <- function(day_df, start = opening_time, end = closing_time, server_speeds = c(1)) {
  avg_wait <- mean(day_df$wait)
  frac_no_wait <- mean(day_df$wait <= 1e-12) # zero tolerance
  frac_wait_ge_service <- mean(day_df$wait >= day_df$service_time)
  total_work <- sum(day_df$work)
  avg_service_time <- mean(day_df$service_time)
  
  # Compute final end time per server; treat unused servers as final_end = 0
  final_end_by_server <- day_df %>% group_by(server) %>% dplyr::summarize(final_end = max(service_end), .groups = "drop")
  final_end_vector <- rep(0, length(server_speeds))
  if (nrow(final_end_by_server) > 0) {
    final_end_vector[final_end_by_server$server] <- final_end_by_server$final_end
  }
  overtime_per_server <- pmax(0, final_end_vector - end)
  total_overtime <- sum(overtime_per_server)
  out <- tibble(
    avg_wait = avg_wait,
    frac_no_wait = frac_no_wait,
    frac_wait_ge_service = frac_wait_ge_service,
    total_work = total_work,
    avg_service_time = avg_service_time,
    total_overtime = total_overtime
  )
  return(out) # Returns a 1-row tibble with these metrics
}

# -------------------------
# SIMULATE MANY DAYS FOR A SETUP
# -------------------------

simulate_setup <- function(num_days = num_days,
                           clients_per_day = clients_per_day,
                           start = opening_time,
                           end = closing_time,
                           work_rate = work_rate,
                           work_shift = work_shift,
                           server_speeds = c(1),
                           progress = FALSE) {
  days <- vector("list", num_days)
  summaries <- vector("list", num_days)
  for (d in seq_len(num_days)) {
    day_df <- simulate_one_day(clients_per_day, start, end, work_rate, work_shift, server_speeds)
    days[[d]] <- day_df
    summaries[[d]] <- compute_day_metrics(day_df, start, end, server_speeds) # computes day metrics each iteration.
    if (progress && d %% 1000 == 0) message("Finished day ", d)
  }
  summaries_df <- bind_rows(summaries)
  out <- list(days = days, summaries = summaries_df)
  return(out) # Returns list(days = list of client-level tibbles, summaries = tibble of per-day metrics).
}

# -------------------------
# FORMAT METRIC STRING: "Mean (SD, MCSE)"
# -------------------------

summarize_metric <- function(x) {
  m <- mean(x)
  s <- sd(x)
  mcse <- s / sqrt(length(x))
  out <- sprintf("%.2f (%.2f, %.2f)", m, s, mcse)
  return(out) # Return formatted string with 2 decimal places.
}

# -------------------------
# BUILD PRESENTATION TABLE
# -------------------------

summary_table <- function(sim_results) {
  res <- sim_results$results
  get_fmt <- function(res_obj, metric) summarize_metric(res_obj$summaries[[metric]])
  variables <- c(
    "Average time spent queueing",
    "Probability of being served immediately",
    "Probability of waiting time exceeding service time",
    "Average time being served",
    "Amount of time spent after 16:00 (hours)",
    "Total volume of work"
  )
  tbl <- tibble(
    Variable = variables,
    `Double (0.95 + 0.95)` = c(
      get_fmt(res$double_slow, "avg_wait"),
      get_fmt(res$double_slow, "frac_no_wait"),
      get_fmt(res$double_slow, "frac_wait_ge_service"),
      get_fmt(res$double_slow, "avg_service_time"),
      get_fmt(res$double_slow, "total_overtime"),
      get_fmt(res$double_slow, "total_work")
    ),
    `Double (1 + 1)` = c(
      get_fmt(res$double_standard, "avg_wait"),
      get_fmt(res$double_standard, "frac_no_wait"),
      get_fmt(res$double_standard, "frac_wait_ge_service"),
      get_fmt(res$double_standard, "avg_service_time"),
      get_fmt(res$double_standard, "total_overtime"),
      get_fmt(res$double_standard, "total_work")
    ),
    `Single (2)` = c(
      get_fmt(res$single_fast, "avg_wait"),
      get_fmt(res$single_fast, "frac_no_wait"),
      get_fmt(res$single_fast, "frac_wait_ge_service"),
      get_fmt(res$single_fast, "avg_service_time"),
      get_fmt(res$single_fast, "total_overtime"),
      get_fmt(res$single_fast, "total_work")
    )
  )
  return(tbl) # Return tibble with rows as variables and columns
}

# ------------------------
# RUN PAIRED SIMULATIONS
# ------------------------
run_all_setups_paired <- function(num_days, clients_per_day,
                                  start, end, work_rate, work_shift,
                                  setups = list(single_fast = c(2),
                                                double_standard = c(1,1),
                                                double_slow = c(0.95,0.95)),
                                  progress = FALSE) {
  
  # Prepare storage: for each setup store list of day tibbles and list of per-day metrics
  results_days <- lapply(names(setups), function(x) vector("list", num_days))
  names(results_days) <- names(setups)
  results_summaries <- lapply(names(setups), function(x) vector("list", num_days))
  names(results_summaries) <- names(setups)
  
  # Loop over days; for each day draw arrivals and works once and reuse for all setups
  for (d in seq_len(num_days)) {
    # 1) Draw arrivals (unsorted) and then sort them so schedule_* functions get sorted tibble.
    arrivals_raw <- runif(clients_per_day, min = start, max = end)
    ord <- order(arrivals_raw)
    arrivals_sorted <- arrivals_raw[ord]
    arrival_df <- tibble(client_id = seq_len(clients_per_day),
                         arrival_time = arrivals_sorted)
    
    # Draw work amounts for clients (one draw per client). We must reorder work to match sorted arrivals.
    work_raw <- rexp(clients_per_day, rate = work_rate) + work_shift
    work_sorted <- work_raw[ord]  # associate each client's work with their arrival after sorting
    
    # Apply each setup to the exact same arrival_df and work_sorted
    for (nm in names(setups)) {
      server_speeds <- setups[[nm]]
      
      if (length(server_speeds) == 1) {
        # single server: service_times = work / speed
        service_times <- service_times_from_work(work_sorted, server_speeds)
        day_client_df <- simulate_single_server_queue(arrival_df, service_times) %>%
          mutate(work = work_sorted, server = 1L) %>%
          dplyr::select(client_id, arrival_time, work, server, service_time, service_start, service_end, wait)
      } else {
        # multi-server: pass arrival_df and work_sorted to scheduler
        day_client_df <- simulate_multi_server_queue(arrival_df, work_sorted, server_speeds) %>%
          dplyr::select(client_id, arrival_time, work, server, service_time, service_start, service_end, wait)
      }
      # store day-level client tibble and metrics
      results_days[[nm]][[d]] <- day_client_df
      results_summaries[[nm]][[d]] <- compute_day_metrics(day_client_df, start = start, end = end, server_speeds = server_speeds)
    } # end setups loop
  } # end days loop
  
  # Combine summaries into tibbles per setup
  summaries_tibble_list <- lapply(results_summaries, bind_rows)
  
  # Build returned results structure similar to run_all_setups: list(results = list(single_fast = list(days=..., summaries=...), ...))
  results <- list()
  for (nm in names(setups)) {
    results[[nm]] <- list(days = results_days[[nm]], summaries = summaries_tibble_list[[nm]])
  }
  out <- list(results = results, setups = setups)
  return(out)
}

# -------------------------
# BUILD PAIRED COMPARISON DATAFRAME
# -------------------------

# Pairs per-day summaries (by index) between Single (2) and Double slow (0.95+0.95)
build_comparison_df <- function(sim_results) {
  res <- sim_results$results
  sum_single <- res$single_fast$summaries
  sum_double_slow <- res$double_slow$summaries
  n1 <- nrow(sum_single); n2 <- nrow(sum_double_slow)
  n <- min(n1, n2)
  paired <- tibble(
    day = seq_len(n),
    avg_wait_single = sum_single$avg_wait[1:n],
    avg_wait_double = sum_double_slow$avg_wait[1:n],
    frac_no_wait_single = sum_single$frac_no_wait[1:n],
    frac_no_wait_double = sum_double_slow$frac_no_wait[1:n],
    frac_wait_ge_single = sum_single$frac_wait_ge_service[1:n],
    frac_wait_ge_double = sum_double_slow$frac_wait_ge_service[1:n]
  )
  return(paired) # Returns tibble with paired metrics.
}

# -------------------------
# MAKE 3-PANEL COMPARISON PLOT DENSITY BLUE 
# -------------------------

make_comparison_plots <- function(sim_results, 
                                  density_bins = 15, 
                                  density_size_range = c(0.3, 1), 
                                  estetic = "hex", 
                                  use_sqrt_fill = TRUE, 
                                  hex_bins = 30) {
  
  # Build paired data frame comparing Single (2) (x-axis) vs Double slow (0.95+0.95) (y-axis)
  paired <- build_comparison_df(sim_results) # Paired, beacause double (0.95) is for y-axis, and single is for x-axis 
  n_paired <- nrow(paired) 
  
  # Find highest value for limit of y-axis 
  y_values <- as.numeric(c(
    paired$avg_wait_double, 
    paired$frac_no_wait_double, 
    paired$frac_wait_ge_double))
  common_range <- range(y_values, na.rm = TRUE)

  # Add a small padding (5% of the range) for visual breathing room
  pad <- if (diff(common_range) == 0) max(0.01, 0.05 * abs(common_range[1])) else 0.05 * diff(common_range)
  common_ylim <- c(common_range[1] - pad, common_range[2] + pad)

  # Reshape to long format so facet_wrap can be used 
  plot_data <- data.frame(
    metric = rep(c("avg_wait", "frac_no_wait", "frac_wait_ge"), each = n_paired),
    single = c(paired$avg_wait_single, paired$frac_no_wait_single, paired$frac_wait_ge_single),
    double = c(paired$avg_wait_double, paired$frac_no_wait_double, paired$frac_wait_ge_double)
  )
  metric_labels <- c(
    avg_wait = "average time queueing",
    frac_no_wait = "probability of no waiting time",
    frac_wait_ge = "probability of wait time exceeding service time"
  )
  # Combine plots 
  if (estetic == "blue") {
    p <- ggplot(plot_data, aes(x = single, y = double)) +
      geom_point(alpha = 0.1, size = 1) +
      geom_density_2d(aes(size = ..level..), bins = density_bins, color = "blue", show.legend = FALSE) +
      scale_size_continuous(range = density_size_range, guide = "none") +
      geom_abline(slope = 1, intercept = 0, color = "black") +
      facet_wrap(~ metric, ncol = 3, labeller = as_labeller(metric_labels)) +
      coord_cartesian(ylim = common_ylim) +
      labs(
        x = "Single server (2 units/h)",
        y = "Double server (0.95 + 0.95 units/h)"
      ) +
      theme_minimal(base_size = 11) +
      theme(
        plot.title = element_text(face = "bold", hjust = 0.5),
        strip.text = element_text(face = "bold"),
        panel.spacing = unit(1, "lines")
      )
  } else if (estetic == "hex") {
    colors_vec <- c("black", "purple", "yellow") # color_midpoint indicates where 'purple' sits between 0 and 1.
    values <- rescale(c(0, 0.5, 1))  # ensure values in [0,1], midpoint at 0.5
    
    # Build facetted plot
    p <- ggplot(plot_data, aes(x = single, y = double)) +
      geom_hex(aes(fill = ..count..), bins = hex_bins, color = NA, show.legend = TRUE) +
      geom_abline(slope = 1, intercept = 0, color = "grey70", linetype = "dashed") +
      facet_wrap(~ metric, ncol = 3, labeller = as_labeller(metric_labels), scales = "fixed") +
      coord_cartesian(ylim = common_ylim) +
      labs(
        x = "Single server (2 units/h)",
        y = "Double server (0.95 + 0.95 units/h)",
        fill = "count"
      ) +
      theme_minimal(base_size = 11) +
      theme(
        strip.text = element_text(face = "bold"),
        axis.title.y = element_text(margin = margin(r = 8)),
        legend.position = "right"
      )
    # Apply fill scale: optionally use sqrt transform to spread out counts
    if (use_sqrt_fill) {
      p <- p + scale_fill_gradientn(colors = colors_vec, values = values, trans = "sqrt")
    } else {
      p <- p + scale_fill_gradientn(colors = colors_vec, values = values)
    }
  }
  print(p)
  invisible(p)
}

# -------------------------
# PRODUCE TABLE AND PRINT COMPARISON PLOTS 
# -------------------------
# Run full simulation for all setups
sim_all <- run_all_setups_paired(num_days = num_days, clients_per_day = clients_per_day, start = opening_time, end = closing_time, work_rate = work_rate, work_shift = work_shift)

# Build and print the presentation table 
presentation_table <- summary_table(sim_all)
View(presentation_table)

# Produce the 3-panel comparison blue density
p_blue <- make_comparison_plots(sim_all, estetic = "blue")
ggsave("output/plot_blue.png", plot = p_blue, width = 10, height = 4)

# Produce the 3-panel comparison hexagon
p_hex <- make_comparison_plots(sim_all, estetic = "hex")
ggsave("output/plot_hex.png", plot = p_hex, width = 10, height = 4)