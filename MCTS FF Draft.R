rm(list=ls())

library(dplyr)
library(ggplot2)
library(foreach)
library(doSNOW)

# Load projection data, position values, & functions
proj <- read.csv("2018_trimmed_model_projections_08182018.csv", stringsAsFactors = FALSE)
proj <- proj[,c("player_id","player_name","pos","team","prediction","adp","adp_stdev")]
pos_values <- read.csv("draft_position_values.csv", stringsAsFactors = FALSE)
source("MCTS Functions.R")

# Variables
draft_position <- 1
nbr_teams <- 10
snake <- 1  # 1 for yes, 0 for no
roster_size <- data.frame(c("QB","RB","WR","TE","DST","K","FLEX"),
                      c(1,2,2,1,1,1,1),
                      c(2,5,5,3,2,1,1))
colnames(roster_size) <- c("pos","starters","max")
max_roster <- 16
players_drafted <- nbr_teams * max_roster
nbr_simulations <- 500
ucb_c <- 216

# Use ADP to Randomize Player Draft Order (heuristic)
draft_board <- adp_simulation(proj)
all_rosters <- create_rosters(nbr_teams)

# Create MCTS dataframe for inpution, create first leaf nodes
curr_node <- get_curr_node(all_rosters, draft_position)
mcts <- data.frame(pick = 0,
                   position = NA,
                   team = draft_position,
                   leaf = curr_node,
                   node = NA,
                   score = 0,
                   visits = 0,
                   ucb1 = 0,
                   avg_score = 0)
mcts$id <- seq.int(nrow(mcts))
avail_pos <- avail_positions(all_rosters, draft_position)
create_node(curr_node, draft_position, avail_pos, mcts, draft_position)
mcts$leaf <- gsub("[|]","",mcts$leaf)
mcts$node <- "S0"
mcts$leaf[mcts$id == 1] <- "S0"
mcts$node[mcts$id == 1] <- NA
mcts_calcs(mcts, ucb_c)


#### MCTS ####

for (draft_position in 1:nbr_teams) {
  # print(paste0("Simulating #",draft_position," Overall Pick..."))
  for (s in c(1:nbr_simulations)) {
    
    print(paste0("#",draft_position," Overall Pick: Simulating ",s,
                 " of ",nbr_simulations," drafts..."))
    
    # Use ADP to Randomize Player Draft Order (heuristic)
    draft_board <- adp_simulation(proj)
    
    #### Simulation with MCTS ####
    if (draft_position > 1) {
      for (i in c(1:(draft_position - 1))) {
        curr_round <- draft_round(i, nbr_teams)
        curr_team <- draft_team(i, curr_round, nbr_teams, snake)
        draft_player(draft_round = curr_round,
                     pick = i,
                     team_nbr = curr_team,
                     avail_pos = avail_positions(all_rosters, curr_team), 
                     all_rosters = all_rosters,
                     draft_board = draft_board,
                     roster_size = roster_size,
                     nbr_rounds = max_roster)
      }
    }
    
    ## Selection
    # Determine number of leaf nodes available
    curr_pick <- draft_position
    root_node <- as.character(mcts$leaf[mcts$id == 1])
    curr_node <- root_node
    nodes_avail <- sum(mcts$node == curr_node, na.rm = TRUE)
    curr_round <- 1
    mcts_calcs(mcts, ucb_c)
    
    # Continue down the tree until new node is found
    while (nodes_avail > 0) {
      # Identify node to traverse
      curr_leaf <- mcts %>% 
        filter(node == curr_node) 
      curr_leaf_maxucb <- max(curr_leaf$ucb1)
      curr_leaf <- curr_leaf %>% 
        filter(ucb1 == curr_leaf_maxucb)
      curr_leaf_minid <- min(curr_leaf$id)
      curr_leaf <- curr_leaf %>% 
        filter(id == curr_leaf_minid)
      
      # Draft player at node
      draft_player(draft_round = curr_round,
                   pick = curr_pick,
                   team_nbr = draft_position,
                   avail_pos = curr_leaf$position, 
                   all_rosters = all_rosters,
                   draft_board = draft_board,
                   roster_size = roster_size,
                   nbr_rounds = max_roster)
      
      # Simulate until next node
      if (next_pick(draft_position, curr_round + 1, nbr_teams, snake)-1 >
          (curr_pick + 1)) {
        for (pick in c((curr_pick + 1):(next_pick(draft_position, 
                                                  curr_round + 1, nbr_teams, snake)-1))) {
          #for (i in c(1:60)) {
          curr_round <- draft_round(pick, nbr_teams)
          curr_team <- draft_team(pick, curr_round, nbr_teams, snake)
          draft_player(draft_round = curr_round,
                       pick = pick,
                       team_nbr = curr_team,
                       avail_pos = avail_positions(all_rosters, curr_team), 
                       all_rosters = all_rosters,
                       draft_board = draft_board,
                       roster_size = roster_size,
                       nbr_rounds = max_roster)
          
        }
      } else {
        pick <- curr_pick
      }
      curr_pick <- pick + 1
      curr_node <- get_curr_node(all_rosters, draft_position)
      nodes_avail <- sum(mcts$node == curr_node, na.rm = TRUE)
    }
    
    ## Expansion
    # Expand leaves if 0 leaf nodes available
    avail_pos <- avail_positions(all_rosters, draft_position)
    create_node(curr_node, curr_pick, avail_pos, mcts, draft_position)
    mcts_calcs(mcts, ucb_c)
    
    # Identify node to traverse
    curr_leaf <- mcts %>% 
      filter(node == curr_node) 
    curr_leaf_maxucb <- max(curr_leaf$ucb1)
    curr_leaf <- curr_leaf %>% 
      filter(ucb1 == curr_leaf_maxucb)
    curr_leaf_minid <- min(curr_leaf$id)
    curr_leaf <- curr_leaf %>% 
      filter(id == curr_leaf_minid)
    
    # Draft player at node
    draft_player(draft_round = curr_round,
                 pick = curr_pick,
                 team_nbr = draft_position,
                 avail_pos = curr_leaf$position, 
                 all_rosters = all_rosters,
                 draft_board = draft_board,
                 roster_size = roster_size,
                 nbr_rounds = max_roster)
    
    curr_node <- get_curr_node(all_rosters, draft_position)
    
    # Simulate rest of draft
    for (pick in c((curr_pick + 1):players_drafted)) {
      #for (i in c(1:60)) {
      curr_round <- draft_round(pick, nbr_teams)
      curr_team <- draft_team(pick, curr_round, nbr_teams, snake)
      draft_player(draft_round = curr_round,
                   pick = pick,
                   team_nbr = curr_team,
                   avail_pos = avail_positions(all_rosters, curr_team), 
                   all_rosters = all_rosters,
                   draft_board = draft_board,
                   roster_size = roster_size,
                   nbr_rounds = max_roster)
      
    }
    score <- roster_score(all_rosters, pos_values, roster_size, draft_position)
    backpropogate(curr_node, score, mcts)
    mcts_calcs(mcts, ucb_c)
    store_scores(all_rosters, pos_values, roster_size, draft_position,
                 get_curr_node(all_rosters,draft_position),s)
    rm(all_rosters)
    all_rosters <- create_rosters(nbr_teams)
  }
  mcts$draft_position <- draft_position
  tryCatch(if (exists("mcts_sims")==FALSE) {
    mcts_sims <- mcts
  } else {
    mcts_sims <- rbind(mcts_sims, mcts)
  },error=function(e){cat("ERROR:",conditionMessage(e),"\n")})
  rm(mcts)
  curr_node <- get_curr_node(all_rosters, draft_position)
  mcts <- data.frame(pick = 0,
                     position = NA,
                     team = draft_position,
                     leaf = curr_node,
                     node = NA,
                     score = 0,
                     visits = 0,
                     ucb1 = 0,
                     avg_score = 0)
  mcts$id <- seq.int(nrow(mcts))
  avail_pos <- avail_positions(all_rosters, draft_position)
  create_node(curr_node, draft_position, avail_pos, mcts, draft_position)
  mcts$leaf <- gsub("[|]","",mcts$leaf)
  mcts$node <- "S0"
  mcts$leaf[mcts$id == 1] <- "S0"
  mcts$node[mcts$id == 1] <- NA
  mcts_calcs(mcts, ucb_c)
}

#### Simple Simulation ####
system.time(
for (i in c(1:players_drafted)) {
  #for (i in c(1:60)) {
  curr_round <- draft_round(i, nbr_teams)
  curr_team <- draft_team(i, curr_round, nbr_teams, snake)
  draft_player(draft_round = curr_round,
               pick = i,
               team_nbr = curr_team,
               avail_pos = avail_positions(all_rosters, curr_team),
               all_rosters = all_rosters,
               draft_board = draft_board,
               roster_size = roster_size,
               nbr_rounds = max_roster)
}
)

cl <- makeCluster(4, type = "SOCK")
registerDoSNOW(cl)

system.time(
  foreach(i=1:players_drafted,
          .combine=rbind,
          .packages='dplyr') %dopar% {
    #for (i in c(1:60)) {
    curr_round <- draft_round(i, nbr_teams)
    curr_team <- draft_team(i, curr_round, nbr_teams, snake)
    draft_player(draft_round = curr_round,
                 pick = i,
                 team_nbr = curr_team,
                 avail_pos = avail_positions(all_rosters, curr_team),
                 all_rosters = all_rosters,
                 draft_board = draft_board,
                 roster_size = roster_size,
                 nbr_rounds = max_roster)
  }
)
stopCluster(cl)

table(roster_sims$team, roster_sims$rank)
roster_sims$my_draft <- ifelse(roster_sims$team == roster_sims$sim_nbr,1,0)
mcts_sims$weighted_score <- mcts_sims$avg_score /(mcts_sims$ucb1/mcts_sims$avg_score)
