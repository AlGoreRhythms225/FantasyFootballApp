# Functions for MCTS

simulate_draft_rank <- function(adp_mean, adp_stdev) {
  return(mean(rnorm(100, mean=adp_mean, sd=adp_stdev)))
}

draft_round <- function(draft_order,nbr_teams) {
  return(ceiling(draft_order/nbr_teams))
}

draft_team <- function(draft_order, curr_round, nbr_teams, snake) {
  if (snake == 1) {
    if (curr_round != 2*(round(curr_round/2))) {
      a <- draft_order - ((curr_round - 1) * nbr_teams)
    } else {
      a <- -(draft_order-((curr_round-1)*nbr_teams) - (nbr_teams + 1))
    }
  } else {
      a <- draft_order - ((curr_round - 1) * nbr_teams)
  }
  return(a)
}

next_pick <- function(draft_position, curr_round, nbr_teams, snake) {
  if (snake == 1) {
    if (curr_round != 2*(round(curr_round/2))) {
      a <- ((curr_round - 1) * nbr_teams) + draft_position
    } else {
      a <- ((curr_round - 1) * nbr_teams) + nbr_teams - draft_position + 1
    }
  } else {
    a <- draft_position + ((curr_round - 1) * nbr_teams)
  }
  return(a)
}

avail_positions <- function(all_rosters, curr_team) {
  avail_qb <- roster_size$max[roster_size$pos == "QB"] - 
    length(all_rosters$player_name[all_rosters$pos=="QB" & 
                                     !is.na(all_rosters$player_name) &
                                     all_rosters$team == curr_team])
  avail_rb <- roster_size$max[roster_size$pos == "RB"] - 
    length(all_rosters$player_name[all_rosters$pos=="RB" &
                                     !is.na(all_rosters$player_name) &
                                     all_rosters$team == curr_team])
  avail_wr <- roster_size$max[roster_size$pos == "WR"] - 
    length(all_rosters$player_name[all_rosters$pos=="WR" &
                                     !is.na(all_rosters$player_name) &
                                     all_rosters$team == curr_team])
  avail_te <- roster_size$max[roster_size$pos == "TE"] - 
    length(all_rosters$player_name[all_rosters$pos=="TE" & 
                                     !is.na(all_rosters$player_name) &
                                     all_rosters$team == curr_team])
  avail_dst <- roster_size$max[roster_size$pos == "DST"] - 
    length(all_rosters$player_name[all_rosters$pos=="DST" & 
                                     !is.na(all_rosters$player_name) &
                                     all_rosters$team == curr_team])
  avail_k <- roster_size$max[roster_size$pos == "K"] - 
    length(all_rosters$player_name[all_rosters$pos=="K" & 
                                     !is.na(all_rosters$player_name) &
                                     all_rosters$team == curr_team])
  avail_flex <- roster_size$max[roster_size$pos == "FLEX"] - 
    length(all_rosters$player_name[all_rosters$pos=="FLEX" & 
                                     !is.na(all_rosters$player_name) &
                                     all_rosters$team == curr_team])
  avail_all <- ifelse(avail_qb>0,"QB",NA)
  avail_all <- append(avail_all,ifelse(avail_rb>0,"RB",NA))
  avail_all <- append(avail_all,ifelse(avail_wr>0,"WR",NA))
  avail_all <- append(avail_all,ifelse(avail_te>0,"TE",NA))
  avail_all <- append(avail_all,ifelse(avail_dst>0,"DST",NA))
  avail_all <- append(avail_all,ifelse(avail_k>0,"K",NA))
  avail_all <- append(avail_all,ifelse(avail_flex>0,"FLEX",NA))
  return(avail_all[!is.na(avail_all)])
}


adp_simulation <- function(proj) {
  tmp_sim <- proj
  tmp_sim$sim_value <- sapply(tmp_sim$adp, 
                              FUN=simulate_draft_rank, 
                              adp_stdev=tmp_sim$adp_stdev)
  tmp_sim$draft_rank <- rank(tmp_sim$sim_value)
  tmp_sim$drafted <- 0
  return(tmp_sim)
}

draft_player <- function(draft_round, pick, team_nbr, avail_pos, all_rosters, 
                         draft_board, roster_size, nbr_rounds) {
  # Check to see if you need to fill the starters before getting backups
  if (draft_round > 1) {
    rounds_left <- nbr_rounds - draft_round + 1
    curr_team <- team_nbr
    roster_status <- all_rosters %>% 
      filter(team == curr_team,
             !is.na(player_id)) %>% 
      group_by(pos) %>% 
      tally()
    roster_status <- merge(roster_status,
                           roster_size,
                           by = "pos",
                           all.y = TRUE)
    roster_status[is.na(roster_status)] <- 0
    roster_status$left_to_draft <- ifelse(roster_status$starters - roster_status$n < 0, 0,
                                          roster_status$starters - roster_status$n)
    players_to_draft <- sum(roster_status$left_to_draft)
    if (players_to_draft == rounds_left) {
      avail_pos <- as.character(roster_status$pos[roster_status$left_to_draft>0])
    }
  }
  
  # Dataframe of all players that can be drafted
  best_avail_df <- draft_board %>% 
    filter(pos %in% avail_pos) %>% 
    filter(drafted == 0)
  
  # Filter Dataframe to best available player, pos, & projected points
  best_avail_player_id <- best_avail_df$player_id[best_avail_df$draft_rank == 
                                                 min(best_avail_df$draft_rank)]
  best_avail_player_name <- best_avail_df$player_name[best_avail_df$draft_rank == 
                                                        min(best_avail_df$draft_rank)]
  best_avail_pos <- best_avail_df$pos[best_avail_df$draft_rank == 
                                        min(best_avail_df$draft_rank)]
  best_avail_pts <- best_avail_df$prediction[best_avail_df$draft_rank == 
                                               min(best_avail_df$draft_rank)]
  
  # Update Draft Board to drafted
  draft_board$drafted[draft_board$player_id == best_avail_player_id] <- 1
  
  # Find nbr of players drafted at given position
  nbr_pos_drafted <- length(all_rosters$player_id[all_rosters$team == team_nbr &
                                                    all_rosters$pos == best_avail_pos &
                                                    !(is.na(all_rosters$player_name))])
  
  # Change position to FLEX if all starting spots are taken
  if (roster_size$starters[roster_size$pos == best_avail_pos] == nbr_pos_drafted &&
      "FLEX" %in% avail_pos) {
    draft_pos <- paste0("FLEX",length(all_rosters$player_id[all_rosters$team == team_nbr &&
                                                              all_rosters$pos == "FLEX"])+1)
  } else {
    draft_pos <- paste0(best_avail_pos,nbr_pos_drafted + 1)
  }
  
  # Update Roster with drafted player
  all_rosters$player_id[(all_rosters$roster_pos == draft_pos & 
                           all_rosters$team==team_nbr)] <- best_avail_player_id
  all_rosters$player_name[(all_rosters$roster_pos == draft_pos & 
                           all_rosters$team==team_nbr)] <- best_avail_player_name
  all_rosters$projected_points[(all_rosters$roster_pos == draft_pos & 
                           all_rosters$team==team_nbr)] <- best_avail_pts
  all_rosters$draft_pos[(all_rosters$roster_pos == draft_pos & 
                                  all_rosters$team==team_nbr)] <- pick
  
  #print(paste0("Round ",draft_round,", Pick ",pick," - ",
  #                     best_avail_player_name,", ",best_avail_pos))
  assign('draft_board',draft_board,envir=.GlobalEnv)
  assign('all_rosters',all_rosters,envir=.GlobalEnv)
}


create_rosters <- function(nbr_teams) {
  for (team in c(1:nbr_teams)) {
    for (pos in c("QB","RB","WR","TE","DST","K","FLEX")) {
      max_n <- roster_size$max[roster_size$pos == pos]
      if (max_n > 0) {
        suffix <- seq(1:max_n)
        pos_vec <- paste0(pos, suffix)
        tmp_roster <- data.frame(team = team,
                                 pos = pos,
                                 roster_pos = pos_vec,
                                 player_id = NA,
                                 player_name = NA,
                                 projected_points = NA,
                                 draft_pos = NA)
        
        tryCatch(if (exists("all_rosters")==FALSE) {
          all_rosters <- tmp_roster
        } else {
          all_rosters <- rbind(all_rosters, tmp_roster)
        },error=function(e){cat("ERROR:",conditionMessage(e),"\n")})      
      }
    }
  }
  return(all_rosters)
}

roster_score <- function(all_rosters, pos_values, roster_size, draft_position) {
  # calculate total points
  total_points <- merge(all_rosters,
                        pos_values[,c(1:2,4:5)],
                        by = "roster_pos")
  total_points <- merge(total_points,
                        roster_size,
                        by = c("pos","starters"))
  total_points$exp_pts <- total_points$projected_points * total_points$val
  total_points[is.na(total_points)] <- 0
  total_points <- total_points %>% 
    group_by(team) %>% 
    summarise(team_points = sum(exp_pts))
  roster_pts <- total_points$team_points[total_points$team == draft_position]
  return(roster_pts)
}

get_curr_node <- function(all_rosters, draft_position) {
  node_df <- all_rosters %>% 
    filter(!is.na(draft_pos)) %>% 
    filter(team == draft_position) %>% 
    arrange(draft_pos)
  curr_node <- paste(node_df$pos, collapse = "|")
  return(curr_node)
}

# Creates the curr_node of the position that will be drafted
get_curr_leaf_node <- function(all_rosters, pos, draft_position) {
  node_df <- all_rosters %>% 
    filter(!is.na(draft_pos)) %>% 
    filter(team == draft_position) %>% 
    arrange(draft_pos)
  curr_node <- paste(node_df$pos, collapse = "|")
  curr_node <- paste0(curr_node,"|",pos)
  return(curr_node)
}

create_node <- function(prev_node, curr_pick, avail_pos, mcts, draft_position) {
  for (p in avail_pos) {
    if (p != "FLEX"){
      mcts <- rbind(mcts,
                    data.frame(pick = curr_pick,
                               position = p,
                               team = draft_position,
                               leaf = get_curr_leaf_node(all_rosters, p, draft_position),
                               node = prev_node,
                               score = 0,
                               visits = 0,
                               ucb1 = 0,
                               avg_score = 0,
                               id = 0))
    }
  }
  mcts$id <- seq.int(nrow(mcts))
  assign('mcts',mcts,envir=.GlobalEnv)
}


mcts_calcs <- function(mcts, ucb_c) {
  mcts$avg_score <- mcts$score/mcts$visits
  global_n <- mcts$visits[mcts$pick == 0]
  mcts$ucb1 <- ifelse(mcts$visits == 0, Inf,
                      mcts$avg_score + (ucb_c*sqrt(log(global_n)/mcts$visits)))
  assign('mcts',mcts,envir=.GlobalEnv)
}


backpropogate <- function(curr_node, score, mcts) {
  while (!is.na(curr_node)) {
    mcts$visits[mcts$leaf == curr_node] <- mcts$visits[mcts$leaf == curr_node] + 1
    mcts$score[mcts$leaf == curr_node] <- mcts$score[mcts$leaf == curr_node] + score
    curr_node <- mcts$node[mcts$leaf == curr_node][1]
  }
  assign('mcts',mcts,envir=.GlobalEnv)
}

store_scores <- function(all_rosters, pos_values, roster_size, draft_position, curr_node, sim_nbr) {
  # calculate total points
  total_points <- merge(all_rosters,
                        pos_values[,c(1:2,4:5)],
                        by = "roster_pos")
  total_points <- merge(total_points,
                        roster_size,
                        by = c("pos","starters"))
  total_points$exp_pts <- total_points$projected_points * total_points$val
  total_points[is.na(total_points)] <- 0
  total_points <- total_points %>% 
    group_by(team) %>% 
    summarise(team_points = sum(exp_pts)) %>% 
    mutate(rank = order(-team_points))
  total_points$sim_nbr <- s
  total_points$draft_sequence <- curr_node

  tryCatch(if (exists("roster_sims")==FALSE) {
    roster_sims <- total_points
  } else {
    roster_sims <- rbind(roster_sims, total_points)
  },error=function(e){cat("ERROR:",conditionMessage(e),"\n")})
  
  assign('roster_sims',roster_sims,envir=.GlobalEnv)
}
