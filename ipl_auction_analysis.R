# --- IPL Auction Simulation: Advanced Analytics & Visualization ---
# Usage: Run this script AFTER 'ipl_auction_simulation.R'

if (!require(dplyr)) install.packages("dplyr")
if (!require(readr)) install.packages("readr")
if (!require(ggplot2)) install.packages("ggplot2")
if (!require(tidyr)) install.packages("tidyr")
if (!require(wordcloud)) install.packages("wordcloud")
if (!require(RColorBrewer)) install.packages("RColorBrewer")
if (!require(gridExtra)) install.packages("gridExtra")
if (!require(ggthemes)) install.packages("ggthemes")

library(dplyr)
library(readr)
library(ggplot2)
library(tidyr)
library(wordcloud)
library(RColorBrewer)
library(gridExtra)
library(ggthemes)

# --- 1. Load Data ---

load_analysis_data <- function(output_dir) {
    if (exists("all_results")) {
        cat("Using 'all_results' from current environment.\n")
        return(all_results)
    } else {
        csv_path <- paste0(output_dir, "/All_Sim_Results.csv")
        if (file.exists(csv_path)) {
            cat(sprintf("Loading data from: %s\n", csv_path))
            return(read_csv(csv_path, show_col_types = FALSE))
        } else {
            stop("Error: 'all_results' not found in memory and 'All_Sim_Results.csv' not found on disk. Please run the simulation first.")
        }
    }
}

# --- 2. Advanced Analysis Functions ---

generate_advanced_plots <- function(all_results, teams_config_base, output_dir_base) {
    output_dir <- paste0(output_dir_base, "/Analysis_Output")
    if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)

    N_SIMS <- max(all_results$Sim_ID)
    cat(sprintf("Analyzing %d simulations...\n", N_SIMS))

    # --- 2.1 The 'Unsold' Graveyard (Word Cloud) ---
    cat("\nGenerating Unsold Graveyard...\n")

    auctions_path <- "d:/IPL auctions simulation/Auctions.csv"
    if (file.exists(auctions_path)) {
        auctions_df <- read_csv(auctions_path, skip = 2, col_names = FALSE, show_col_types = FALSE)
        if (ncol(auctions_df) >= 19) {
            auctions_df <- auctions_df %>%
                mutate(Full_Name = paste(X4, X5))
        }
        all_player_names <- unique(auctions_df$Full_Name)
    } else {
        all_player_names <- unique(all_results$Player)
    }

    sold_counts <- all_results %>%
        group_by(Player) %>%
        summarise(Sold_Count = n_distinct(Sim_ID))

    unsold_analysis <- data.frame(Player = all_player_names) %>%
        left_join(sold_counts, by = "Player") %>%
        mutate(
            Sold_Count = ifelse(is.na(Sold_Count), 0, Sold_Count),
            Unsold_Count = N_SIMS - Sold_Count
        ) %>%
        filter(Unsold_Count > 0) %>%
        arrange(desc(Unsold_Count))

    png(paste0(output_dir, "/5_Unsold_Graveyard.png"), width = 800, height = 800)
    set.seed(1234)
    if (nrow(unsold_analysis) > 0) {
        wordcloud(
            words = unsold_analysis$Player, freq = unsold_analysis$Unsold_Count, min.freq = 5,
            max.words = 100, random.order = FALSE, rot.per = 0.35,
            colors = brewer.pal(8, "Dark2"), scale = c(3, 0.5)
        )
    } else {
        plot.new()
        text(0.5, 0.5, "No Unsold Players!", cex = 2)
    }
    dev.off()

    # --- 2.2 Purse Depletion Curve ---
    cat("Generating Purse Depletion Curve...\n")

    all_sets <- sort(unique(all_results$Set_No))
    all_sims <- unique(all_results$Sim_ID)
    all_teams <- unique(teams_config_base$Team)

    actual_spend <- all_results %>%
        group_by(Sim_ID, Team, Set_No) %>%
        summarise(Set_Spend = sum(Price), .groups = "drop")

    full_grid <- expand.grid(
        Sim_ID = all_sims,
        Team = all_teams,
        Set_No = all_sets
    )

    purse_depletion <- full_grid %>%
        left_join(actual_spend, by = c("Sim_ID", "Team", "Set_No")) %>%
        mutate(Set_Spend = ifelse(is.na(Set_Spend), 0, Set_Spend)) %>%
        group_by(Sim_ID, Team) %>%
        arrange(Set_No) %>%
        mutate(Cumulative_Spend = cumsum(Set_Spend)) %>%
        ungroup()

    initial_purses <- teams_config_base %>% select(Team, Purse_Lakhs)

    avg_depletion <- purse_depletion %>%
        group_by(Team, Set_No) %>%
        summarise(Avg_Cum_Spend = mean(Cumulative_Spend), .groups = "drop") %>%
        left_join(initial_purses, by = "Team") %>%
        mutate(Remaining = Purse_Lakhs - Avg_Cum_Spend)

    start_points <- initial_purses %>%
        mutate(Set_No = 0, Avg_Cum_Spend = 0, Remaining = Purse_Lakhs)

    plot_data_depletion <- bind_rows(start_points, avg_depletion) %>%
        arrange(Team, Set_No)

    p_depletion <- ggplot(plot_data_depletion, aes(x = Set_No, y = Remaining / 100, color = Team, group = Team)) +
        geom_line(linewidth = 1) +
        geom_point(size = 2) +
        scale_y_continuous(labels = scales::comma) +
        labs(
            title = "Purse Depletion Strategy", subtitle = "Average Purse Remaining by Set (Corrected)",
            y = "Purse Remaining (Cr)", x = "Set Number"
        ) +
        theme_minimal()

    ggsave(paste0(output_dir, "/6_Purse_Depletion.png"), p_depletion, width = 10, height = 6, bg = "white")

    # --- 2.3 The Desperation Index ---
    cat("Generating Desperation Index...\n")
    desperation_index <- all_results %>%
        mutate(Overpay = Price - Estimated_Val) %>%
        group_by(Team) %>%
        summarise(
            Total_Spend = sum(Price),
            Avg_Overpay = mean(Overpay),
            .groups = "drop"
        ) %>%
        arrange(desc(Avg_Overpay))

    p_desperation <- ggplot(desperation_index, aes(x = reorder(Team, Avg_Overpay), y = Avg_Overpay, fill = Avg_Overpay > 0)) +
        geom_col() +
        coord_flip() +
        scale_fill_manual(values = c("TRUE" = "#e31a1c", "FALSE" = "#33a02c"), name = "Status", labels = c("Value Buyer", "Panic Buyer")) +
        labs(
            title = "The Desperation Index", subtitle = "Who overpays? (Avg Price Paid - Estimated Value)",
            y = "Avg Overpay (Lakhs)", x = "Team"
        ) +
        theme_minimal()

    ggsave(paste0(output_dir, "/7_Desperation_Index.png"), p_desperation, width = 8, height = 6, bg = "white")

    # --- 2.4 Squad DNA (Stacked Radial/Bar) ---
    cat("Generating Squad DNA...\n")
    squad_dna <- all_results %>%
        group_by(Team, Role) %>%
        summarise(Avg_Count = n() / N_SIMS, .groups = "drop")

    p_dna <- ggplot(squad_dna, aes(x = Role, y = Avg_Count, fill = Team)) +
        geom_bar(stat = "identity", position = "dodge") +
        facet_wrap(~Team, ncol = 2) +
        labs(title = "Squad Composition DNA", subtitle = "Average Players per Role", y = "Count") +
        theme_bw() +
        theme(axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.5), legend.position = "none")

    ggsave(paste0(output_dir, "/8_Squad_DNA.png"), p_dna, width = 10, height = 12, bg = "white")

    # --- 2.5 Failure Rate ---
    cat("Generating Failure Rate Chart...\n")
    failures <- all_results %>%
        group_by(Sim_ID, Team) %>%
        summarise(Bought = n(), .groups = "drop") %>%
        left_join(teams_config_base %>% select(Team, Slots_Left), by = "Team") %>%
        mutate(
            Unfilled = Slots_Left - Bought,
            Failed = Unfilled > 0
        ) %>%
        group_by(Team) %>%
        summarise(Failure_Rate = mean(Failed) * 100)

    p_failure <- ggplot(failures, aes(x = reorder(Team, Failure_Rate), y = Failure_Rate)) +
        geom_col(fill = "orange") +
        coord_flip() +
        labs(
            title = "Budget/Slot Failure Rate", subtitle = "% of Sims where team failed to fill all slots",
            y = "Failure Rate (%)", x = "Team"
        ) +
        theme_minimal()

    ggsave(paste0(output_dir, "/9_Failure_Rate.png"), p_failure, width = 8, height = 5, bg = "white")

    cat("\nAll Basic Advanced Analytics Completed.\n")
}

# --- 3. Missing Visualization: Broadcast Style Squads ---

generate_squad_visualization <- function(all_results, squads_df_base, sim_id_to_plot = 1, output_dir_base) {
    output_dir <- paste0(output_dir_base, "/Analysis_Output/Squad_Charts")
    if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)

    cat(sprintf("\nGenerating Broadcast-Style Squad List for Sim ID %d...\n", sim_id_to_plot))

    # Filter data for specific sim
    sim_sales <- all_results %>% filter(Sim_ID == sim_id_to_plot)

    # Team Colors
    team_colors <- c(
        "CSK" = "#FFFF3C", "DC" = "#0078BC", "GT" = "#1B2133", "KKR" = "#3A225D",
        "LSG" = "#A0E9FF", "MI" = "#004BA0", "PBKS" = "#DD1F2D", "RCB" = "#EC1C24",
        "RR" = "#EA1A85", "SRH" = "#F7A721"
    )

    bg_colors <- c(
        "CSK" = "#000000", "DC" = "#FFFFFF", "GT" = "#B7B7B7", "KKR" = "#F2C75C",
        "LSG" = "#000000", "MI" = "#B7B7B7", "PBKS" = "#E6E6E6", "RCB" = "#000000",
        "RR" = "#254AA5", "SRH" = "#000000"
    )

    teams <- unique(sim_sales$Team)
    plots_list <- list()

    for (tm in teams) {
        # Combine Retained (from squads_df_base) + New Buys
        retained <- squads_df_base %>%
            filter(Team == tm) %>%
            mutate(Status = "Retained", Price = "Retained") %>%
            select(Player, Status, Role, Price)
        new_buys <- sim_sales %>%
            filter(Team == tm) %>%
            mutate(Status = "New Buy", Price = paste0(Price, " L")) %>%
            select(Player, Status, Role, Price)

        full_squad <- bind_rows(retained, new_buys)

        # Pre-calculate y positions
        n_players <- nrow(full_squad)
        # Ensure at least one row to avoid seq errors (though squad should never be empty)
        if (n_players > 0) {
            full_squad$y_pos <- seq(0.85, 0.85 - ((n_players - 1) * 0.04), length.out = n_players)
        } else {
            full_squad$y_pos <- numeric(0)
        }

        # Create Table Plot
        p <- ggplot(data = full_squad) +
            theme_void() +
            annotation_custom(grid::textGrob(tm, gp = grid::gpar(fontsize = 20, fontface = "bold", col = team_colors[tm])), xmin = 0, xmax = 1, ymin = 0.9, ymax = 1) +
            annotation_custom(grid::rectGrob(gp = grid::gpar(fill = bg_colors[tm], alpha = 0.2)), xmin = 0, xmax = 1, ymin = 0, ymax = 1) +
            geom_text(aes(x = 0.1, y = y_pos, label = Player), hjust = 0, size = 3.5, fontface = "bold") +
            geom_text(aes(x = 0.6, y = y_pos, label = Role), hjust = 0, size = 3, color = "gray30") +
            geom_text(aes(x = 0.9, y = y_pos, label = Price), hjust = 1, size = 3.5, color = "darkgreen")

        plots_list[[tm]] <- p
    }

    # Arrange 2 per page
    team_pairs <- split(teams, ceiling(seq_along(teams) / 2))

    for (i in seq_along(team_pairs)) {
        pair <- team_pairs[[i]]
        if (length(pair) == 2) {
            g <- arrangeGrob(plots_list[[pair[1]]], plots_list[[pair[2]]], ncol = 2)
            ggsave(paste0(output_dir, "/Squads_Page_", i, ".png"), g, width = 12, height = 8, bg = "white")
        } else {
            g <- arrangeGrob(plots_list[[pair[1]]], ncol = 2)
            ggsave(paste0(output_dir, "/Squads_Page_", i, ".png"), g, width = 12, height = 8, bg = "white")
        }
    }

    cat(sprintf("Broadcast Squad Charts saved to: %s\n", output_dir))
}
