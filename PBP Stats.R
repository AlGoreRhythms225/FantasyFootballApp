## Take play by play data, calculate metrics, and aggregate across a season ##

pbp_stats <- function() {
  
  print("Calculating Play by Play metrics...")
  connection <- dbConnect(SQLite(),"Data/pbp_db")
  play_data <- tbl(connection, "nflfastR_pbp")
  play_data <- play_data %>% collect()
  dbDisconnect(connection)
  
  # Clean dataframe and add additional columns
  # play_data <- play_data %>% 
  #   clean_pbp() %>% 
  #   add_xpass() %>% 
  #   add_xyac() %>% 
  #   add_qb_epa()
  # Commenting this out since there is a lot of 
  
  
  #### Play Data Metrics ####
  
  # Additional columns for DVOA 
  play_data$ydstogo5 <- ifelse(play_data$ydstogo < 5,
                               "0-5",
                               ifelse(play_data$ydstogo < 10,
                                      "5-10",
                                      ifelse(play_data$ydstogo < 15,
                                             "10-15",
                                             ifelse(play_data$ydstogo < 20,
                                                    "15-20","20+"))))
  
  play_data$yrdline100_rnd <- 5 * round(play_data$yardline_100/5)
  play_data$game_minutes_remaining <- round(play_data$game_seconds_remaining/60)
  play_data$score_diff_bucket <- as.factor(ifelse(play_data$score_differential==0,0,
                                        ifelse(play_data$score_differential>0 & play_data$score_differential<4,'0-3',
                                        ifelse(play_data$score_differential>3 & play_data$score_differential<8,'4-7',
                                        ifelse(play_data$score_differential>7 & play_data$score_differential<15,'8-14',
                                        ifelse(play_data$score_differential>14 & play_data$score_differential<22,'15-21',
                                        ifelse(play_data$score_differential>21,'>22+',
                                        ifelse(play_data$score_differential<0 & play_data$score_differential>-4,'-(0-3)',
                                        ifelse(play_data$score_differential<-3 & play_data$score_differential>-8,'-(4-7)',
                                        ifelse(play_data$score_differential<-7 & play_data$score_differential>-15,'-(8-14)',
                                        ifelse(play_data$score_differential<-14 & play_data$score_differential>-22,'-(15-21)',
                                               '-(22+)')))))))))))
  
  # Calculate value of individual play for VOA
  downyards <- play_data %>% 
    group_by(down, ydstogo, yrdline100_rnd, game_minutes_remaining, score_diff_bucket) %>%
    summarise(avgdownyds = mean(yards_gained),
              sddownyds = sd(yards_gained),
              avgpoints = 6*mean(touchdown),
              prob1stdown = sum(first_down)/n(),
              probturn = (sum(interception)+sum(fumble))/n()) %>% 
    ungroup()
  
  downyards$avgdownyds <- ifelse(is.na(downyards$avgdownyds),
                                     0,
                                     downyards$avgdownyds)
  downyards$sddownyds <- ifelse(is.na(downyards$sddownyds),
                                    0,
                                    downyards$sddownyds)
  downyards$avgpoints <- ifelse(is.na(downyards$avgpoints),
                                    0,
                                    downyards$avgpoints)
  downyards$prob1stdown <- ifelse(is.na(downyards$prob1stdown),
                                      0,
                                      downyards$prob1stdown)
  downyards$probturn <- ifelse(is.na(downyards$probturn),
                                   0,
                                   downyards$probturn)

  # Join back to play_data to add voa and normalized voa to dataset
  play_data <- merge(play_data,
                     downyards,
                     by = c("down","ydstogo","yrdline100_rnd","game_minutes_remaining","score_diff_bucket"))
  
  play_data$ydnorm_voa <- pnorm(play_data$yards_gained,
                                mean = play_data$avgdownyds,
                                sd = play_data$sddownyds)
  play_data$ydnorm_voa <- ifelse(play_data$ydnorm_voa==0.5, 0, 
                                  ifelse(play_data$sddownyds==0,0,
                                         ifelse(play_data$ydnorm_voa<0.5,
                                                -2*(0.5-play_data$ydnorm_voa),
                                                2*(play_data$ydnorm_voa-0.5))))
  
  play_data$yds_voa <- play_data$yards_gained - play_data$avgdownyds
  play_data[,c("avgdownyds","sddownyds","avgpoints","prob1stdown","probturn")] <- NULL
  rm(downyards)
  
  # Calculate value of individual play for DVOA (value considering defensive team that year)
  downteam <- play_data %>% 
    filter(!is.na(defteam)) %>% 
    group_by(play_type, down, ydstogo5, season, defteam) %>%
    summarise(avgdownyds = mean(yards_gained),
              sddownyds = sd(yards_gained),
              avgpoints = 6*mean(touchdown),
              prob1stdown = sum(first_down)/n(),
              probturn = (sum(interception)+sum(fumble))/n())
  
  downteam$avgdownyds <- ifelse(is.na(downteam$avgdownyds),
                                     0,
                                     downteam$avgdownyds)
  downteam$sddownyds <- ifelse(is.na(downteam$sddownyds),
                                    0,
                                    downteam$sddownyds)
  downteam$avgpoints <- ifelse(is.na(downteam$avgpoints),
                                    0,
                                    downteam$avgpoints)
  downteam$prob1stdown <- ifelse(is.na(downteam$prob1stdown),
                                      0,
                                      downteam$prob1stdown)
  downteam$probturn <- ifelse(is.na(downteam$probturn),
                                   0,
                                   downteam$probturn)
  
  play_data <- merge(play_data,
                     downteam,
                     by = c("play_type","down","ydstogo5","season","defteam"))
  
  play_data$ydnorm_dvoa <- pnorm(play_data$yards_gained,
                                 mean = play_data$avgdownyds,
                                 sd = play_data$sddownyds)
  
  play_data$ydnorm_dvoa <- ifelse(play_data$ydnorm_dvoa==0.5, 0, 
                                 ifelse(play_data$sddownyds==0,0,
                                        ifelse(play_data$ydnorm_dvoa<0.5,
                                               -2*(0.5-play_data$ydnorm_dvoa),
                                               2*(play_data$ydnorm_dvoa-0.5))))
  
  play_data$yds_dvoa <- play_data$yards_gained - play_data$avgdownyds
  play_data[,c("avgdownyds","sddownyds","avgpoints","prob1stdown","probturn")] <- NULL
  rm(downteam)
  
  ### Pass Plays ###
  qb_data <- play_data %>%
    group_by(season, passer_id) %>% 
    filter(qb_spike == 0,
           play_type == "pass") %>% 
    summarise(games = n_distinct(game_id),
              pass_att = sum(pass_attempt),
              pass_comp = sum(complete_pass),
              pass_yds = sum(yards_gained),
              pass_tds = sum(pass_touchdown),
              pass_int = sum(interception),
              fumbles = sum(fumble_lost),
              yac = sum(yards_after_catch, na.rm = T),
              air_yards = sum(air_yards, na.rm = T),
              yds_dvoa = sum(yds_dvoa),
              ydnorm_dvoa = sum(ydnorm_dvoa),
              yds_voa = sum(yds_voa),
              ydnorm_voa = sum(ydnorm_voa),
              epa = sum(qb_epa, na.rm = T),
              cpoe = sum(cpoe, na.rm = T),
              wpa = sum(wpa, na.rm = T),
              dropbacks = sum(qb_dropback),
              shotgun_formations = sum(shotgun),
              no_huddle_plays = sum(no_huddle),
              times_hit = sum(qb_hit),
              times_sacked = sum(sack),
              first_downs = sum(first_down))
  
  #qb_data[is.na(qb_data)] <- 0
  colnames(qb_data)[colnames(qb_data)=="passer_id"] <- "player_id"
  qb_data <- qb_data[qb_data$player_id != "None",]
  qb_data <- qb_data[qb_data$player_id != "0",]
  qb_data <- qb_data[!is.na(qb_data$player_id),]
    
  ### Receiver Stats ###
  rec_data <- play_data %>%
    group_by(season, receiver_id) %>% 
    filter(qb_spike == 0,
           play_type == "pass") %>% 
    summarise(games = n_distinct(game_id),
              targets = sum(pass_attempt),
              rec = sum(complete_pass),
              rec_yds = sum(yards_gained),
              rec_tds = sum(pass_touchdown),
              yac = sum(yards_after_catch),
              fumbles = sum(fumble_lost),
              yac = sum(yards_after_catch, na.rm = T),
              air_yards = sum(air_yards, na.rm = T),
              yds_dvoa = sum(yds_dvoa),
              ydnorm_dvoa = sum(ydnorm_dvoa),
              yds_voa = sum(yds_voa),
              ydnorm_voa = sum(ydnorm_voa),
              epa = sum(epa, na.rm = T),
              wpa = sum(wpa, na.rm = T),
              first_downs = sum(first_down))
  
  colnames(rec_data)[colnames(rec_data)=="receiver_id"] <- "player_id"
  rec_data <- rec_data[rec_data$player_id != "None",]
  rec_data <- rec_data[rec_data$player_id != "0",]
  rec_data <- rec_data[!is.na(rec_data$player_id),]
  
  ### Rushing stats ###
  rush_data <- play_data %>%
    group_by(season, rusher_id) %>% 
    filter(play_type == "run") %>% 
    summarise(games = n_distinct(game_id),
              rush_att = sum(rush_attempt),
              rush_yds = sum(yards_gained),
              rush_tds = sum(rush_touchdown),
              fumbles = sum(fumble_lost),
              yds_dvoa = sum(yds_dvoa),
              ydnorm_dvoa = sum(ydnorm_dvoa),
              yds_voa = sum(yds_voa),
              ydnorm_voa = sum(ydnorm_voa),
              epa = sum(epa, na.rm = T),
              wpa = sum(wpa, na.rm = T),
              first_downs = sum(first_down))
  
  ## get rush locations to join back
  # rush_location <- play_data %>% 
  #   group_by(season, rusher_id, run_location, run_gap) %>% 
  #   summarise(plays = sum(rush_attempt))
  # 
  # rush_location <- dcast(rush_location, season + rusher_id ~ run_location + run_gap)
  # names(rush_location) <- gsub("_NA","", names(rush_location))
  # names(rush_location) <- gsub("NA_","", names(rush_location))
  # names(rush_location)[names(rush_location)=='NA'] <- 'unknown_loc'
  # rush_location[is.na(rush_location)] <- 0
  # rush_location$unknown_loc <- rush_location$unknown_loc + rush_location$left + rush_location$middle_end + rush_location$middle_tackle + 
  #   rush_location$right + rush_location$end + rush_location$tackle
  # rush_location[,c("left","middle_end","middle_tackle","right","end","tackle")] <- NULL
  # names(rush_location)[!(names(rush_location) %in% 
  #                          c("season","rusher_id"))] <- paste0('rush_',
  #                                                              names(rush_location)[!(names(rush_location) %in% c("season","rusher_id"))])
  # 
  # rush_data <- merge(rush_data,
  #                    rush_location,
  #                    by = c("season","rusher_id"))
  
  #rush_data[is.na(rush_data)] <- 0
  colnames(rush_data)[colnames(rush_data)=="rusher_id"] <- "player_id"
  rush_data <- rush_data[rush_data$player_id != "None",]
  rush_data <- rush_data[rush_data$player_id != "0",]
  rush_data <- rush_data[!is.na(rush_data$player_id),]

  ## Kicking stats ###
  xp_data <- play_data %>%
    group_by(season, kicker_player_id) %>%
    filter(play_type == "extra_point") %>%
    summarise(games = n_distinct(game_id),
              xp_att = sum(extra_point_attempt),
              xp_made = sum(success))

  fg_data <- play_data %>% 
    filter(play_type == 'field_goal') %>% 
    mutate(fg_made = ifelse(field_goal_result=='made',1,0)) %>% 
    mutate(fg_0119_att  = ifelse(kick_distance<20,field_goal_attempt,0),
           fg_0119_made = ifelse(kick_distance<20,fg_made,0),
           fg_2029_att  = ifelse(kick_distance>19 & kick_distance<30,field_goal_attempt,0),
           fg_2029_made = ifelse(kick_distance>19 & kick_distance<30,fg_made,0),
           fg_3034_att  = ifelse(kick_distance>29 & kick_distance<35,field_goal_attempt,0),
           fg_3034_made = ifelse(kick_distance>29 & kick_distance<35,fg_made,0),
           fg_3539_att  = ifelse(kick_distance>34 & kick_distance<40,field_goal_attempt,0),
           fg_3539_made = ifelse(kick_distance>34 & kick_distance<40,fg_made,0),
           fg_4044_att  = ifelse(kick_distance>39 & kick_distance<45,field_goal_attempt,0),
           fg_4044_made = ifelse(kick_distance>39 & kick_distance<45,fg_made,0),
           fg_4549_att  = ifelse(kick_distance>44 & kick_distance<50,field_goal_attempt,0),
           fg_4549_made = ifelse(kick_distance>44 & kick_distance<50,fg_made,0),
           fg_5054_att  = ifelse(kick_distance>49 & kick_distance<55,field_goal_attempt,0),
           fg_5054_made = ifelse(kick_distance>49 & kick_distance<55,fg_made,0),
           fg_5560_att  = ifelse(kick_distance>54 & kick_distance<60,field_goal_attempt,0),
           fg_5560_made = ifelse(kick_distance>54 & kick_distance<60,fg_made,0),
           fg_60plus_att = ifelse(kick_distance>59,field_goal_attempt,0),
           fg_60plus_made = ifelse(kick_distance>59,fg_made,0),
           kick_value = fg_made - fg_prob) %>%
    group_by(season, kicker_player_id) %>%
    summarise(fg_0119_att  = sum(fg_0119_att),
              fg_0119_made = sum(fg_0119_made),
              fg_2029_att  = sum(fg_2029_att),
              fg_2029_made = sum(fg_2029_made),
              fg_3034_att  = sum(fg_3034_att),
              fg_3034_made = sum(fg_3034_made),
              fg_3539_att  = sum(fg_3539_att),
              fg_3539_made = sum(fg_3539_made),
              fg_4044_att  = sum(fg_4044_att),
              fg_4044_made = sum(fg_4044_made),
              fg_4549_att  = sum(fg_4549_att),
              fg_4549_made = sum(fg_4549_made),
              fg_5054_att  = sum(fg_5054_att),
              fg_5054_made = sum(fg_5054_made),
              fg_5560_att  = sum(fg_5560_att),
              fg_5560_made = sum(fg_5560_made),
              fg_60plus_att = sum(fg_60plus_att),
              fg_60plus_made = sum(fg_60plus_made),
              total_fg_att = sum(field_goal_attempt),
              total_fg_made = sum(fg_made),
              kick_value = sum(kick_value))
  
  kick_data <- merge(xp_data,
                     fg_data,
                     by = c("season","kicker_player_id"),
                     all = TRUE)
  
  rm(fg_data, xp_data)
  kick_data[is.na(kick_data)] <- 0  
  colnames(kick_data)[colnames(kick_data)=="kicker_player_id"] <- "player_id"
  kick_data <- kick_data[kick_data$player_id != "None",]
  kick_data <- kick_data[kick_data$player_id != "0",]
  kick_data <- kick_data[!is.na(kick_data$player_id),]

  ## Defensive player stats
  def_data <- calculate_player_stats_def(play_data, weekly = FALSE) 
  #def_data <- def_data %>% 
  #  select()
    
  ## Total games per player
  games_played <- play_data %>% 
    select(season, game_id, contains("player_id")) %>% 
    gather(variable, value, -c(season, game_id)) %>% 
    filter(!is.na(value)) %>% 
    group_by(season, value, game_id) %>% 
    ungroup()
  
  games_played$gsis_id <- decode_ids(games_played$value)
  
  games_played <- games_played %>% 
    group_by(season, gsis_id)  %>% 
    summarise(games = n_distinct(game_id))
  
  ### Combine all stats ###
  all_pbp_data <- plyr::rbind.fill(qb_data,
                                   rec_data,
                                   rush_data,
                                   kick_data)
  all_pbp_data[is.na(all_pbp_data)] <- 0
  
  # Map new_ids to gsis_id
  all_pbp_data$gsis_id <- decode_ids(all_pbp_data$player_id)
  all_pbp_data$player_id <- NULL

  # Flatten dataframe
  all_pbp_data <- all_pbp_data %>% 
    group_by(gsis_id, season) %>%
    summarise_at(vars(-games), sum)   
  
  # Add additional metrics
  all_pbp_data$yds_voa_pp <- ifelse((all_pbp_data$dropbacks + all_pbp_data$rush_att + all_pbp_data$targets) == 0,0,
                                (all_pbp_data$yds_voa/(all_pbp_data$dropbacks + all_pbp_data$rush_att + all_pbp_data$targets)))
  all_pbp_data$yds_dvoa_pp <- ifelse((all_pbp_data$dropbacks + all_pbp_data$rush_att + all_pbp_data$targets) == 0,0,
                                    (all_pbp_data$yds_dvoa/(all_pbp_data$dropbacks + all_pbp_data$rush_att + all_pbp_data$targets)))
  all_pbp_data$ydnorm_voa_pp <- ifelse((all_pbp_data$dropbacks + all_pbp_data$rush_att + all_pbp_data$targets) == 0,0,
                                    (all_pbp_data$ydnorm_voa/(all_pbp_data$dropbacks + all_pbp_data$rush_att + all_pbp_data$targets)))
  all_pbp_data$ydnorm_dvoa_pp <- ifelse((all_pbp_data$dropbacks + all_pbp_data$rush_att + all_pbp_data$targets) == 0,0,
                                    (all_pbp_data$ydnorm_dvoa/(all_pbp_data$dropbacks + all_pbp_data$rush_att + all_pbp_data$targets)))
  all_pbp_data$cpoe <- ifelse(all_pbp_data$pass_att == 0, 0, (all_pbp_data$cpoe / all_pbp_data$pass_att))
  all_pbp_data$aDOT <- ifelse((all_pbp_data$pass_att + all_pbp_data$targets) == 0,0,
                              all_pbp_data$air_yards / (all_pbp_data$pass_att +
                                                          all_pbp_data$targets))
  all_pbp_data$yds_per_rush <- ifelse(all_pbp_data$rush_att == 0,0,
                                      all_pbp_data$rush_yds / all_pbp_data$rush_att)
  all_pbp_data$yds_per_rec <- ifelse(all_pbp_data$rec == 0,0,
                                     all_pbp_data$rec_yds / all_pbp_data$rec)
  all_pbp_data$rec_per_target <- ifelse(all_pbp_data$targets == 0,0,
                                        all_pbp_data$rec / all_pbp_data$targets)
  all_pbp_data$yac_per_rec <- ifelse(all_pbp_data$rec == 0,0,
                                     all_pbp_data$yac / all_pbp_data$rec)
  all_pbp_data$pass_comp_perc <- ifelse(all_pbp_data$pass_att == 0,0,
                                        all_pbp_data$pass_comp / all_pbp_data$pass_att)
  
  all_pbp_data <- merge(all_pbp_data,
                        games_played,
                        by = c("season","gsis_id"),
                        all.x = TRUE)

  # Export Data
  write.csv(all_pbp_data, "Data/season_pbp_stats.csv", row.names = FALSE)
  
  rm(all_pbp_data, games_played, kick_data, qb_data, rush_data, rec_data, connection)
  
  
  #### Coaching tendencies
  play_data$pos_coach <- ifelse(play_data$posteam_type=='away',play_data$away_coach, play_data$home_coach)
  
  coach_df <- play_data %>%
    filter(play_type %in% c('run','pass'),
           posteam != '',
           season > 2005, #the xpass column is null before 2006
           !(is.na(xpass))) %>% 
    mutate(run_oa = ifelse(play_type=='run' & xpass>=0.5, (xpass-0.5)/0.5, 0),
           pass_oa = ifelse(play_type=='pass' & xpass<0.5,(0.5-xpass)/0.5,0),
           run_voa = ifelse(play_type=='run',yds_voa,0),
           pass_voa = ifelse(play_type=='pass',yds_voa,0),
           run_voa_unexp = ifelse(play_type=='run' & xpass>=0.5, yds_voa, 0),
           pass_voa_unexp = ifelse(play_type=='pass' & xpass<0.5, yds_voa, 0),
           unexp_run = ifelse(play_type=='run' & xpass>=0.5, 1, 0),
           unexp_pass = ifelse(play_type =='pass' & xpass<0.5, 1, 0),
           exp_pass = ifelse(xpass<0.5,0,1),
           exp_run = ifelse(xpass<0.5,1,0)) %>% 
    group_by(season, pos_coach, posteam, play_type) %>% 
    summarise(nbr = n(),
              games = n_distinct(week),
              pass_oa = sum(pass_oa, na.rm = T),
              run_oa = sum(run_oa, na.rm = T),
              exp_pass = sum(exp_pass, na.rm = T),
              exp_run = sum(exp_run, na.rm = T),
              unexp_run = sum(unexp_run),
              unexp_pass = sum(unexp_pass),
              run_voa = sum(run_voa),
              pass_voa = sum(pass_voa),
              run_voa_unexp = sum(run_voa_unexp),
              pass_voa_unexp = sum(pass_voa_unexp)) %>% 
    pivot_wider(names_from = play_type, values_from = nbr, values_fill = 0) %>% 
    ungroup() %>% 
    group_by(season, pos_coach, posteam, games) %>%
    summarise(predictability = (sum(pass_oa) + sum(run_oa)) / (sum(pass) + sum(run)),
              pass = sum(pass),
              run = sum(run),
              exp_pass = sum(exp_pass),
              exp_run = sum(exp_run),
              unexp_pass = sum(unexp_pass),
              unexp_run = sum(unexp_run),
              run_voa = sum(run_voa)/sum(run),
              pass_voa = sum(pass_voa)/sum(pass),
              run_voa_unexp = sum(run_voa_unexp)/sum(unexp_run),
              pass_voa_unexp = sum(pass_voa_unexp)/sum(unexp_pass)) %>% 
    mutate(pass_per_game = pass / games,
           run_per_game = run / games,
           pass_plays_oa = (pass - exp_pass) / pass,
           run_plays_oa = (run - exp_run) / run) %>%
    ungroup() %>% 
    mutate_at(c("predictability","pass_plays_oa","run_plays_oa"), ~(scale(.) %>% as.vector))
  
  ### Get QB1, QB2, RB1, RB2, etc. splits - ONLY AVAILABLE FROM 2012 ON
  
  # ## Snaps per player
  # # Get snaps
  # snaps <- load_snap_counts(seasons = TRUE) %>% 
  #   mutate(season = as.numeric(season),
  #          week = as.numeric(week))
  # 
  # # Get gsis_id from players df - need to remove NA so inner join is used
  # snaps <- merge(snaps,
  #                players[,c("pfr_id","gsis_id")],
  #                by.x = c("pfr_player_id"),
  #                by.y = c("pfr_id"))
  # 
  # # Tie players to depth chart at the beginning of the game
  # depth_charts <- load_depth_charts(2001:2022)
  # depth_charts <- depth_charts %>% 
  #   filter(!(position %in% c("KR","PR","UK","LS"))) %>% 
  #   mutate(season = as.numeric(season),
  #          week = as.numeric(week))
  # 
  # snaps <- merge(snaps,
  #                depth_charts[,c("season","week","gsis_id","depth_team")],
  #                by = c("season","week","gsis_id"))
  
  write.csv(coach_df, "Data/coach_stats.csv", row.names = FALSE)
  
 
  
}
