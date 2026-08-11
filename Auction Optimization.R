library(Rglpk)
library(dplyr)
library(ffanalytics)
library(magrittr)

current_year_proj <- projections_table(scrape_data(src = c("CBS", "ESPN", "FantasyPros", "FFToday", 
                                                           "NumberFire", "Yahoo"),
                                                   pos = c("QB","RB","WR","TE","DST","K"), 
                                                   season = season, 
                                                   week = 0))

auction_data <- current_year_proj %>% 
  add_player_info() %>% 
  add_aav(sources = c("FFC", "CBS", "MFL", "NFL")) %>% 
  mutate(ffa_name = paste0(first_name," ",last_name)) %>% 
  filter(avg_type == "robust") %>% 
  select(id, ffa_name, pos, team, points, aav, floor_rank) %>% 
  set_colnames(c("id","name","pos","team","points","cost", "risk"))

#auction_data <- read.csv("ffa_customrankings2020-0.csv", stringsAsFactors = F)
#auction_data <- auction_data[,c("playerId","player","position","team","points","auctionValue","risk")]
#names(auction_data) <- c("id","name","pos","team","points","cost", "risk")
auction_data <- auction_data[auction_data$pos %in% c("QB","RB","WR","TE","DST","K"),]
auction_data$cost[is.na(auction_data$cost)] <- 0
auction_data$risk[is.na(auction_data$risk)] <- 0
auction_data$risk <- 0  # Since current file has no risk, we will assume no risk assumption
auction_data$cost[auction_data$cost < 1] <- 1


# Roster Info
qb_starters <- 1
rb_starters <- 2
wr_starters <- 2
te_starters <- 1
dst_starters <- 1
k_starters <- 1
total_starters <- 9    # Starters from above + flex positions

# Add'l parameters
max_cost <- 190        # This is the cost for your starters, not your total roster
max_inflation <- 0.10  # How much higher (as a %) are you willing to go above the avg cost?
max_risk <- 1          # How much risk are you willing to incur?


## Run Optimization algorithm
auction_data$inflatedCost <- auction_data$cost * (1 + max_inflation)
nbr_players <- length(auction_data$name)
var_types <- rep("B", nbr_players)

A <- rbind(as.numeric(auction_data$pos == "QB"),  # num QB
           as.numeric(auction_data$pos == "RB"),  # num RB
           as.numeric(auction_data$pos == "WR"),  # num WR
           as.numeric(auction_data$pos == "TE"),  # num TE
           as.numeric(auction_data$pos == "DST"), # num DST
           as.numeric(auction_data$pos == "K"),   # num K
           diag(auction_data$risk),               # player's risk
           auction_data$inflatedCost,             # total cost
           rep(1,nbr_players))                    # num of players in starting lineup     

dir <- c("==",
         ">=",
         ">=",
         ">=",
         "==",
         "==",
         rep("<=", nbr_players),
         "<=",
         "==")

b <- c(qb_starters,
       rb_starters,
       wr_starters,
       te_starters,
       dst_starters,
       k_starters,
       rep(max_risk, nbr_players),
       max_cost,
       total_starters)

sol <- Rglpk_solve_LP(obj = auction_data$points, mat = A, dir = dir, rhs = b, types = var_types, max = TRUE)
auction_data$draft <- sol$solution
auction_draft <- as.data.frame(auction_data[auction_data$draft == 1,])
auction_draft$total_cost <- sum(auction_draft$inflatedCost)
auction_draft$total_points <- sum(auction_draft$points)

