# IPL Auction Simulation - 1K RUNS (PARALLEL EDITION)
# --- 0. Libraries ---
if (!require(dplyr)) install.packages("dplyr")
if (!require(readr)) install.packages("readr")
if (!require(stringr)) install.packages("stringr")
if (!require(tidyr)) install.packages("tidyr")
if (!require(ggplot2)) install.packages("ggplot2")
if (!require(doParallel)) install.packages("doParallel")
if (!require(foreach)) install.packages("foreach")

library(dplyr)
library(readr)
library(stringr)
library(tidyr)
library(ggplot2)
library(doParallel)
library(foreach)

# --- 1. Global Config & Data Loading ---
load_config <- function(auctions_path, squads_path) {
  # 1.1 Teams Config
  teams_config_base <- data.frame(
    Team = c("CSK", "DC", "GT", "KKR", "LSG", "MI", "PBKS", "RCB", "RR", "SRH"),
    Purse_Cr = c(43.40, 21.80, 12.90, 64.30, 22.95, 2.75, 11.50, 16.40, 16.05, 25.50),
    Slots_Left = c(9, 8, 5, 13, 6, 5, 4, 8, 9, 10),
    Overseas_Slots = c(4, 5, 4, 6, 4, 1, 2, 2, 1, 2),
    stringsAsFactors = FALSE
  )
  teams_config_base$Purse_Lakhs <- teams_config_base$Purse_Cr * 100

  # 1.2 Hype Data
  hype_data <- list(
    "Ackeem Auguste" = 351,
    "Adam Milne" = 338,
    "Akash Deep" = 226,
    "Akeal Hosein" = 376,
    "Akshat Raghuvanshi" = 150,
    "Aman Rao" = 150,
    "Anrich Nortje" = 527,
    "Atit Sheth" = 263,
    "Auqib Nabi" = 677,
    "Ben Duckett" = 376,
    "Cameron Green" = 1504,
    "Charith Asalanka" = 564,
    "Cooper Connolly" = 301,
    "Daniel Sams" = 489,
    "David Miller" = 376,
    "Devon Conway" = 602,
    "Edhen Apple Tom" = 150,
    "Finn Allen" = 301,
    "Gerald Coetzee" = 226,
    "Harsh Tyagi" = 226,
    "Jacob Duffy" = 376,
    "Jake Fraser-McGurk" = 376,
    "Jamie Overton" = 226,
    "Jamie Smith" = 752,
    "Jonny Bairstow" = 376,
    "Josh Inglis" = 202,
    "Kartik Sharma" = 301,
    "Kyle Jamieson" = 301,
    "Kyle Mayers" = 564,
    "Liam Livingstone" = 978,
    "Luke Wood" = 414,
    "Lungi Ngidi" = 677,
    "Matheesha Pathirana" = 677,
    "Matt Henry" = 527,
    "Matthew Potts" = 338,
    "Michael Bracewell" = 451,
    "Mitchell Owen" = 451,
    "Mukul Choudhary" = 150,
    "Mustafizur Rahman" = 302,
    "Nathan Smith" = 414,
    "Navdeep Saini" = 376,
    "Naveen Ul Haq" = 439,
    "Prashant Veer" = 226,
    "Prithvi Shaw" = 451,
    "Quinton De Kock" = 577,
    "Rachin Ravindra" = 301,
    "Rahul Chahar" = 301,
    "Raj Limbani" = 301,
    "Ravi Bishnoi" = 827,
    "Roston Chase" = 489,
    "Sahil Parekh" = 226,
    "Salil Arora" = 226,
    "Salman Nizar" = 150,
    "Sarfaraz Khan" = 527,
    "Saumya Pandey" = 188,
    "Shai Hope" = 489,
    "Shivam Mavi" = 150,
    "Shivam Shukla" = 150,
    "Spencer Johnson" = 451,
    "Sunny Sandhu" = 226,
    "Tim Seifert" = 414,
    "Tom Banton" = 414,
    "Tristan Stubbs" = 715,
    "Tushar Raheja" = 150,
    "Venkatesh Iyer" = 1204,
    "Vicky Ostwal" = 226,
    "Wiaan Mulder" = 376,
    "William O'Rourke" = 414,
    "William Sutherland" = 414,
    "Yash Dhull" = 226,
    "Yashraj Punja" = 150
  )

  # 1.3 Load Files
  auctions_df <- read_csv(auctions_path, skip = 2, col_names = FALSE, show_col_types = FALSE)
  squads_df_base <- read_csv(squads_path, show_col_types = FALSE)

  # 1.4 Clean Data
  target_cols <- c(
    "SrNo", "Set No.", "Code", "First Name", "Surname", "Country", "State", "Age",
    "Specialism", "Batting Style", "Bowling Style", "Test caps", "ODI caps", "T20 caps",
    "IPL", "Old Team", "Old IPL", "Status", "Reserve Price Rs Lakh"
  )
  if (ncol(auctions_df) >= 19) colnames(auctions_df)[1:19] <- target_cols

  safe_numeric <- function(x) {
    val <- as.numeric(as.character(x))
    val[is.na(val)] <- 0
    return(val)
  }

  auctions_df <- auctions_df %>%
    filter(!is.na(`Set No.`) & `Set No.` != "Set No." & !str_starts(as.character(`SrNo`), "List")) %>%
    mutate(
      `Set No.` = safe_numeric(`Set No.`),
      `Test caps` = safe_numeric(`Test caps`), `ODI caps` = safe_numeric(`ODI caps`),
      `T20 caps` = safe_numeric(`T20 caps`), `IPL` = safe_numeric(`IPL`),
      Age = safe_numeric(Age),
      Full_Name = paste(`First Name`, Surname),
      Specialism = toupper(Specialism),
      Reserve_Price = ceiling(safe_numeric(`Reserve Price Rs Lakh`) / 5) * 5
    )

  # 1.5 Pre-Calculate Value
  auctions_df$Estimated_Value <- 0
  for (i in 1:nrow(auctions_df)) {
    p_row <- auctions_df[i, ]
    stats_val <- sqrt((p_row$IPL * 15) + (p_row$`T20 caps` * 10)) * 5
    stats_val <- max(stats_val, p_row$Reserve_Price)
    for (h in names(hype_data)) {
      if (grepl(h, p_row$Full_Name, ignore.case = TRUE)) {
        stats_val <- hype_data[[h]]
        break
      }
    }
    auctions_df$Estimated_Value[i] <- stats_val
  }

  return(list(
    teams_config = teams_config_base,
    squads_df = squads_df_base,
    auctions_df = auctions_df,
    hype_data = hype_data
  ))
}

# --- 2. Helper Functions (Must be self-contained for parallel) ---

get_increment <- function(current_price) {
  if (current_price < 100) {
    return(5)
  }
  if (current_price < 200) {
    return(10)
  }
  if (current_price < 500) {
    return(20)
  }
  return(25)
}

# Standardize Bowling
standardize_bowling <- function(raw_style) {
  if (is.na(raw_style) || raw_style == "" || raw_style == "None") {
    return("None")
  }
  s <- str_to_lower(raw_style)
  if (grepl("leg", s) && grepl("right", s)) {
    return("RIGHT ARM Leg Spin")
  }
  if (grepl("off", s) && grepl("right", s)) {
    return("RIGHT ARM Off Spin")
  }
  if (grepl("chinaman", s) || (grepl("slow", s) && grepl("unorthodox", s))) {
    return("LEFT ARM Slow Unorthodox")
  }
  if (grepl("orthodox", s) && grepl("left", s)) {
    return("LEFT ARM Slow Orthodox")
  }
  if (grepl("fast", s)) {
    if (grepl("medium", s)) {
      if (grepl("left", s)) {
        return("LEFT ARM Fast Medium")
      }
      return("RIGHT ARM Fast Medium")
    }
    if (grepl("left", s)) {
      return("LEFT ARM Fast")
    }
    return("RIGHT ARM Fast")
  }
  if (grepl("medium", s)) {
    if (grepl("left", s)) {
      return("LEFT ARM Medium")
    }
    return("RIGHT ARM Medium")
  }
  return(raw_style)
}

analyze_squad <- function(team_name, current_squad_df) {
  my_squad <- current_squad_df %>% filter(Team == team_name)
  have_bat <- sum(grepl("BATTER", my_squad$Role, ignore.case = TRUE) & !grepl("WK", my_squad$Role))
  have_bowl <- sum(grepl("BOWLER", my_squad$Role, ignore.case = TRUE))
  have_ar <- sum(grepl("ALL-ROUNDER", my_squad$Role, ignore.case = TRUE))
  have_wk <- sum(grepl("WK|WICKETKEEPER", my_squad$Role, ignore.case = TRUE))
  have_overseas_wk <- sum(grepl("WK|WICKETKEEPER", my_squad$Role, ignore.case = TRUE) & my_squad$`Overseas?` == "Yes")
  expensive_wks <- sum(grepl("WK|WICKETKEEPER", my_squad$Role, ignore.case = TRUE) & my_squad$Deduction > 400)

  return(list(
    BATTER = have_bat, BOWLER = have_bowl, ALL_ROUNDER = have_ar, WICKETKEEPER = have_wk,
    OVERSEAS_WK = have_overseas_wk, EXPENSIVE_WK = expensive_wks
  ))
}

calculate_max_limit <- function(player_row, team_data, current_squad_df) {
  target_template <- list(BATTER = 7, BOWLER = 8, ALL_ROUNDER = 5, WICKETKEEPER = 3)

  if (team_data$Slots_Left <= 0) {
    return(0)
  }
  if (team_data$Purse_Lakhs < player_row$Reserve_Price) {
    return(0)
  }
  if (player_row$Country != "India" && team_data$Overseas_Slots <= 0) {
    return(0)
  }

  squad_stats <- analyze_squad(team_data$Team, current_squad_df)

  is_wk <- grepl("WICKETKEEPER", player_row$Specialism)
  is_overseas <- player_row$Country != "India"

  if (is_wk && squad_stats$EXPENSIVE_WK >= 1) {
    if (player_row$Estimated_Value > 200 || player_row$Reserve_Price > 100) {
      return(0)
    }
  }
  if (is_wk && is_overseas && squad_stats$OVERSEAS_WK >= 1) {
    return(0)
  }

  needs <- list(
    BATTER = max(0.5, 1 + (target_template$BATTER - squad_stats$BATTER) * 0.15),
    BOWLER = max(0.5, 1 + (target_template$BOWLER - squad_stats$BOWLER) * 0.15),
    ALL_ROUNDER = max(0.5, 1 + (target_template$ALL_ROUNDER - squad_stats$ALL_ROUNDER) * 0.20),
    WICKETKEEPER = 1 + (target_template$WICKETKEEPER - squad_stats$WICKETKEEPER) * 0.30
  )
  if (squad_stats$WICKETKEEPER < 2) needs$WICKETKEEPER <- needs$WICKETKEEPER * 2.5

  role <- player_row$Specialism
  mult <- 1.0
  if (role == "BATTER") {
    mult <- needs$BATTER
  } else if (role == "BOWLER") {
    mult <- needs$BOWLER
  } else if (role == "ALL-ROUNDER") {
    mult <- needs$ALL_ROUNDER
  } else if (is_wk) mult <- needs$WICKETKEEPER

  val <- player_row$Estimated_Value * mult
  budget_per_slot <- team_data$Purse_Lakhs / team_data$Slots_Left
  if (budget_per_slot > 300) val <- val * 1.5

  reserve <- (team_data$Slots_Left - 1) * 30
  max_affordable <- team_data$Purse_Lakhs - reserve
  final_limit <- min(val, max_affordable)
  return(round(final_limit / 5) * 5)
}

# --- 3. THE SIMULATION WORKER FUNCTION ---
run_simulation <- function(sim_id, teams_config_base, squads_df_base, auctions_df) {
  current_teams <- teams_config_base
  running_squads <- squads_df_base

  # Outputs
  sim_sales <- data.frame()

  sets <- sort(unique(auctions_df$`Set No.`))

  for (s in sets) {
    set_players <- auctions_df %>% filter(`Set No.` == s)
    set_players <- set_players[sample(nrow(set_players)), ] # Randomize order within set

    for (i in 1:nrow(set_players)) {
      p_row <- set_players[i, ]

      # Calc Limits
      team_limits <- numeric(nrow(current_teams))
      names(team_limits) <- current_teams$Team
      for (t in 1:nrow(current_teams)) {
        team_limits[t] <- calculate_max_limit(p_row, current_teams[t, ], running_squads)
      }

      interested <- names(team_limits)[team_limits >= p_row$Reserve_Price]

      if (length(interested) == 0) {
        next
      }

      # Bidding War
      current_bid <- p_row$Reserve_Price
      active <- interested
      winner <- ""
      runner_up <- "None" # NEW: Track runner up for Network Graph

      if (length(active) == 1) {
        winner <- active[1]
      } else {
        while (length(active) > 1) {
          inc <- get_increment(current_bid)
          next_bid <- current_bid + inc
          still_in <- c()

          # Who stays in?
          for (tm in active) {
            limit <- team_limits[[tm]]
            purse <- current_teams$Purse_Lakhs[current_teams$Team == tm]
            if (limit >= next_bid && purse >= next_bid) still_in <- c(still_in, tm)
          }

          if (length(still_in) == 0) {
            # Everyone drops out at next_bid. Winner is random from previous active.
            winner <- sample(active, 1)
            # Runner up is anyone else who was active
            others <- active[active != winner]
            if (length(others) > 0) runner_up <- sample(others, 1)
            break
          } else if (length(still_in) == 1) {
            current_bid <- next_bid
            winner <- still_in[1]
            # Runner up was someone from 'active' who is NOT in 'still_in'
            losers <- setdiff(active, still_in)
            if (length(losers) > 0) runner_up <- sample(losers, 1)
            break
          } else {
            current_bid <- next_bid
            active <- still_in
          }
        }
      }
      if (winner == "") winner <- active[1]

      # Update Team State
      w_idx <- which(current_teams$Team == winner)
      current_teams$Purse_Lakhs[w_idx] <- current_teams$Purse_Lakhs[w_idx] - current_bid
      current_teams$Slots_Left[w_idx] <- current_teams$Slots_Left[w_idx] - 1
      if (p_row$Country != "India") current_teams$Overseas_Slots[w_idx] <- current_teams$Overseas_Slots[w_idx] - 1

      # Add to results
      # We keep this lean to save memory
      sim_sales <- rbind(sim_sales, data.frame(
        Sim_ID = sim_id,
        Player = p_row$Full_Name,
        Team = winner,
        Price = current_bid,
        Role = p_row$Specialism,
        Runner_Up = runner_up,
        Estimated_Val = p_row$Estimated_Value,
        Set_No = s
      ))

      # Add to internal squad for logic
      new_entry <- data.frame(
        Team = winner, Status = "New Buy", Player = p_row$Full_Name,
        Role = p_row$Specialism, Deduction = current_bid,
        `Overseas?` = ifelse(p_row$Country != "India", "Yes", "No"),
        check.names = F
      )
      running_squads <- bind_rows(running_squads, new_entry)
    }
  }
  return(sim_sales)
}

# --- 4. EXECUTE PARALLEL SIMULATIONS ---

run_multi_simulation <- function(n_sims, teams_config_base, squads_df_base, auctions_df) {
  cat(sprintf("Initializing Cluster for %d simulations...\n", n_sims))

  # Setup Cluster
  num_cores <- parallel::detectCores()
  use_cores <- max(1, floor(num_cores * 0.75)) # Use 75%
  cl <- makeCluster(use_cores)
  registerDoParallel(cl)

  # Export variables/functions to cluster
  cat("Running Simulations (this may take time)...\n")

  start_time <- Sys.time()

  # The Main Loop
  all_results <- foreach(
    i = 1:n_sims,
    .combine = bind_rows,
    .packages = c("dplyr"),
    .export = c("run_simulation", "calculate_max_limit", "get_increment", "analyze_squad", "standardize_bowling")
  ) %dopar% {
    # Run 1 sim
    run_simulation(i, teams_config_base, squads_df_base, auctions_df)
  }

  stopCluster(cl)
  end_time <- Sys.time()

  cat(sprintf("Done! %d simulations completed in %.2f minutes.\n", n_sims, as.numeric(difftime(end_time, start_time, units = "mins"))))
  return(all_results)
}

# --- 5. DATA ANALYSIS & VISUALIZATION ---

generate_basic_plots <- function(all_results, output_dir_base) {
  output_dir <- paste0(output_dir_base, "/Analysis_Output")
  if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)

  # 5.1 Player Valuation (Violin Data)
  top_players <- all_results %>%
    group_by(Player) %>%
    summarise(Avg_Price = mean(Price)) %>%
    arrange(desc(Avg_Price)) %>%
    slice(1:20) %>%
    pull(Player)

  violin_data <- all_results %>% filter(Player %in% top_players)

  p_violin <- ggplot(violin_data, aes(x = reorder(Player, Price), y = Price, fill = Player)) +
    geom_violin(trim = FALSE, alpha = 0.7) +
    geom_jitter(width = 0.1, size = 0.5, alpha = 0.2) +
    coord_flip() +
    labs(title = "Price Volatility of Top Stars (1000 Sims)", x = "Player", y = "Price (Lakhs)") +
    theme_minimal() +
    theme(legend.position = "none")

  ggsave(paste0(output_dir, "/1_Volatility_Violin.png"), p_violin, width = 10, height = 12, bg = "white")

  # 5.2 Destiny Matrix (Heatmap)
  destiny_counts <- all_results %>%
    filter(Player %in% top_players) %>%
    group_by(Player, Team) %>%
    summarise(Count = n())

  p_heatmap <- ggplot(destiny_counts, aes(x = Team, y = Player, fill = Count)) +
    geom_tile(color = "white") +
    scale_fill_viridis_c(option = "magma", name = "Frequency") +
    labs(title = "The Destiny Matrix: Where are players likely to go?", x = "Team", y = "Player") +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))

  ggsave(paste0(output_dir, "/2_Destiny_Heatmap.png"), p_heatmap, width = 12, height = 10, bg = "white")

  # 5.3 Bidding War Network
  has_ggraph <- require("ggraph")
  has_tidygraph <- require("tidygraph")

  if (has_ggraph & has_tidygraph) {
    cat("\nGenerating Network Graph...\n")
    war_edges <- all_results %>%
      filter(Runner_Up != "None", Price > 200) %>%
      group_by(Team, Runner_Up) %>%
      summarise(Weight = n()) %>%
      ungroup() %>%
      rename(from = Team, to = Runner_Up)

    graph <- as_tbl_graph(war_edges, directed = FALSE)

    p_net <- ggraph(graph, layout = "linear", circular = TRUE) +
      geom_edge_arc(aes(width = Weight, alpha = Weight), color = "orange") +
      scale_edge_width(range = c(0.2, 3)) +
      geom_node_point(size = 8, color = "#1e1e1e") +
      geom_node_text(aes(label = name), color = "white", fontface = "bold") +
      labs(title = "Bidding War Network (Who fights whom?)", subtitle = "Thicker lines = More frequent battles") +
      theme_void() +
      theme(plot.background = element_rect(fill = "gray90"))

    ggsave(paste0(output_dir, "/3_Bidding_War_Network.png"), p_net, width = 10, height = 10)
  } else {
    cat("\nggraph/tidygraph missing. Generating Bidding War Heatmap instead.\n")
    war_heatmap_data <- all_results %>%
      filter(Runner_Up != "None", Price > 200) %>%
      group_by(Team, Runner_Up) %>%
      summarise(Battles = n()) %>%
      ungroup()

    p_war_heat <- ggplot(war_heatmap_data, aes(x = Team, y = Runner_Up, fill = Battles)) +
      geom_tile(color = "white") +
      scale_fill_gradient(low = "#ffeda0", high = "#f03b20") +
      labs(title = "Bidding War Intensity", subtitle = "Who fights whom? (Alternative to Network Graph)", x = "Winner", y = "Runner Up") +
      theme_minimal()

    ggsave(paste0(output_dir, "/3_Bidding_War_Heatmap.png"), p_war_heat, width = 10, height = 8, bg = "white")
  }

  # 5.4 Inflation Analysis
  inflation_data <- all_results %>%
    mutate(Premium = (Price - Estimated_Val) / Estimated_Val * 100) %>%
    group_by(Set_No) %>%
    summarise(Avg_Premium = mean(Premium, na.rm = TRUE))

  p_inflation <- ggplot(inflation_data, aes(x = Set_No, y = Avg_Premium)) +
    geom_line(color = "red", linewidth = 1.2) +
    geom_point(size = 3) +
    geom_hline(yintercept = 0, linetype = "dashed") +
    labs(title = "Auction Inflation by Set", subtitle = "When does the market crash?", y = "Avg % Premium over Value", x = "Set Number") +
    theme_minimal()

  ggsave(paste0(output_dir, "/4_Market_Dynamics.png"), p_inflation, width = 10, height = 6, bg = "white")

  # 5.5 The "Heist" List
  heist_list <- all_results %>%
    mutate(Discount = Estimated_Val - Price) %>%
    arrange(desc(Discount)) %>%
    head(20) %>%
    select(Sim_ID, Player, Team, Price, Estimated_Val, Discount)

  write_csv(heist_list, paste0(output_dir, "/Top_Heists_Data.csv"))

  cat("\nSimulation and Analysis Complete. Check 'Analysis_Output' folder.\n")
}
