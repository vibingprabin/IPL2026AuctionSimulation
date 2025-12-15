# IPL Auction Simulation 2026

A Monte Carlo simulation of the IPL 2026 Mega Auction to predict player destinations, valuations, and team spending patterns.

![R](https://img.shields.io/badge/R-276DC3?style=flat&logo=r&logoColor=white)
![Simulations](https://img.shields.io/badge/Monte%20Carlo-1000%2B%20Runs-orange)

## About

I built this simulation to try and predict the possiblities within the auction.

The simulation tries to model the auction as close as possible to the real auction.It arguably isn't a feasible endeavour, as the thought process and approach of each team is not possible to be modeled and the performances and potential of players aren't considered above the no of caps and hype data.

## How It Works

**Player Pool**: Official squads and auction list with 350 players, their base prices, and international caps.

**Team Constraints**: Each team starts with their real retained squad, remaining purse, and overseas slots.

**Valuation Model**: Players get estimated values based on IPL experience, T20 caps, and social media hype data.

**Bidding Wars**: Teams compete based on their needs (batters, bowlers, all-rounders) and available budget.

**Randomization**: Player order within sets is randomized, creating different outcomes each run.

Running 1000+ simulations reveals probability distributions for where each player lands, price volatility showing which stars have stable vs unpredictable valuations, and team strategies emerging across hundreds of auction scenarios.

## Expected Outcomes

### Price Volatility

The violin plot shows how player prices vary across simulations. Wide distributions mean high uncertainty. These players could go cheap or instigate some bidding wars.

![Price Volatility](Analysis_Output/1_Volatility_Violin.png)

### The Destiny Matrix

This heatmap reveals which teams are most likely to sign each player. Darker cells indicate stronger likelihood.

![Destiny Matrix](Analysis_Output/2_Destiny_Heatmap.png)

### Bidding War Intensity

Shows which team pairs most frequently battle for the same players.

![Bidding Wars](Analysis_Output/3_Bidding_War_Heatmap.png)

### Market Dynamics

Tracks inflation and deflation through the auction sets.
![Market Dynamics](Analysis_Output/4_Market_Dynamics.png)

### Desperation Index

Ranks team spending discipline. But this indicates the teams with higher budgets are bullied into overspending and the team with less budgets are forced to get players who are available for cheap.

![Desperation Index](Analysis_Output/5_Desperation_Index.png)

### Role Competition

Shows which player roles trigger the most bidding wars for each team. Reveals if teams fight harder for bowlers, batters, or all-rounders.

![Role Competition](Analysis_Output/6_Role_Competition.png)

### Overseas Premium

Compares average prices paid for overseas vs Indian players by role. Shows where teams are willing to pay extra for foreign talent.

![Overseas Premium](Analysis_Output/7_Overseas_Premium.png)

### Team Strategy Profile

Spending distribution across roles for each team. Shows how much of each team's budget goes to batters, bowlers, all-rounders, and wicketkeepers.

![Team Strategy](Analysis_Output/8_Team_Strategy.png)

### Bidding Rivalries
Based on runner-up data from bidding wars, this section demonstrates which team pairs most frequently compete for the same players.

![Bidding Rivalries](Analysis_Output/9_Bidding_Rivalries.png)

### Squad Charts

Squad lists showing the complete roster with prices.

![Squad Charts Example](Squad_Charts/Squad_Page_1.png)
![Squad Charts Example](Squad_Charts/Squad_Page_2.png)
![Squad Charts Example](Squad_Charts/Squad_Page_3.png)
![Squad Charts Example](Squad_Charts/Squad_Page_4.png)
![Squad Charts Example](Squad_Charts/Squad_Page_5.png)

## Usage

```r
# Load the simulation
source("main.R")

# Run a single simulation (about 10 seconds)
run_ipl_auction(mode = "single")

# Run full Monte Carlo analysis (1000 simulations, 5-10 minutes)
run_ipl_auction(mode = "monte_carlo", n_sims = 1000)
```

Required packages are auto-installed on first run: dplyr, readr, stringr, tidyr, ggplot2, doParallel, foreach, gridExtra, scales.

### Output Files

**Output/** contains single simulation CSV results.

**Analysis_Output/** contains all visualization PNGs and aggregated data.

**Squad_Charts/** contains broadcast-style team roster images.

## Data Files

**Auctions.csv**: Player pool with stats, base prices, and specialisms.

**Squads.csv**: Current retained/released players for each franchise.
