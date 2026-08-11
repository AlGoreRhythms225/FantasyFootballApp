## Combine historical raw projection data and current season projections ##

combine_projections <- function(season) {
  print(paste0("Combining historical and ", season, " projections..."))
  
  historical_proj <- read.csv("Data/all_combined_projections.csv", stringsAsFactors = FALSE)
  new_proj <- read.csv(paste0(season,"/raw_projections_",season,".csv"), stringsAsFactors = FALSE)
  players <- read.csv("Data/players.csv", stringsAsFactors = FALSE)
  analysts <- read.csv("Data/analysts.csv", stringsAsFactors = FALSE)
  
  # Take out any projections in historical from current year
  historical_proj <- historical_proj[historical_proj$season != season,]
  
  # change new column names to match historical column names
  names(new_proj)[names(new_proj) == "fumbles_lost"] = "fumbles"
  names(new_proj)[names(new_proj) == "ret_tds"] = "return_tds"
  names(new_proj)[names(new_proj) == "team.x"] = "team"
  names(new_proj)[names(new_proj) == "rec_tgt"] = "targets"
  names(new_proj)[names(new_proj) == "site_pts"] = "pts"
  names(new_proj)[names(new_proj) == "dst_ret_tds"] = "fumbles_td"
  names(new_proj)[names(new_proj) == "gsisplayerid"] = "gsis_id"
  
  # Add additional columns not found on new_proj
  new_proj$season <- season
  
  # Join to get analyst ID
  new_proj <- merge(new_proj,
                    analysts[,c("analystId","analystName")],
                    by.x = "data_src",
                    by.y = "analystName")
  names(new_proj)[names(new_proj) == "analystId"] <- "analyst_id"
  
  # Find consistent columns and merge the 2 dataframes
  new_proj <- new_proj[,c(intersect(names(new_proj),names(historical_proj)))]
  new_proj$trim_name <- clean_trim_name(new_proj$trim_name, new_proj$position)  
  
  int_names <- intersect(names(new_proj), names(historical_proj))
  new_proj <- rbind(new_proj[,int_names],
                    historical_proj[,int_names])
  
  # Standardize positions
  new_proj$pos[new_proj$pos == "D"] <- "DST"
  new_proj$pos[new_proj$pos == "DEF"] <- "DST"
  new_proj$pos[new_proj$pos == "WR,RB"] <- "WR"
  
  # Go back and impute previous years missing gsis_ids
  new_proj$name <- trimws(new_proj$name)
  new_proj2 <- merge(new_proj,
                     players[,c("gsis_id","trim_name","ff_position","mfl_id")],
                     by.x = c("trim_name","pos"),
                     by.y = c("trim_name","ff_position"))
  new_proj2$gsis_id.y <- ifelse(!is.na(new_proj2$gsis_id.x),
                                ifelse(new_proj2$gsis_id.x != new_proj2$gsis_id.y,
                                       ifelse(nchar(new_proj2$gsis_id.x)>9,new_proj2$gsis_id.x,
                                              new_proj2$gsis_id.y),
                                       new_proj2$gsis_id.y),
                                new_proj2$gsis_id.y)
  new_proj2$gsis_id.x <- NULL
  names(new_proj2)[names(new_proj2) == "gsis_id.y"] <- "gsis_id"
  new_proj2$pos <- NULL
  
  # new_proj2 <- new_proj2 %>% 
  #   arrange(gsis_id, player_id, name, trim_name, position, team, draft_year, season, games, 
  #           analyst_id, pass_att, pass_comp, pass_yds, pass_tds, pass_int, rush_att,
  #           rush_yds, rush_tds, fumbles, targets, rec, rec_yds, rec_tds, return_tds, 
  #           two_pts, fumbles_td, pts)
  
  write.csv(new_proj2, "Data/all_combined_projections.csv", row.names = FALSE)
  
  
  ## TAKE RAW PROJECTIONS AND AGGREGATE PER PLAYER PER SEASON ###
  
  # Impute NAs with Median, aggregate by analyst
  new_proj2 <- new_proj2 %>% 
    group_by(gsis_id, mfl_id, trim_name, season, analyst_id) %>% 
    fill(position, team, games)
  
  new_proj2 <- new_proj2 %>% 
    group_by(gsis_id, mfl_id, trim_name, season) %>% 
    mutate(pass_att= ifelse(is.na(pass_att), median(pass_att, na.rm=TRUE), pass_att),
           pass_comp= ifelse(is.na(pass_comp), median(pass_comp, na.rm=TRUE), pass_comp),
           pass_yds= ifelse(is.na(pass_yds), median(pass_yds, na.rm=TRUE), pass_yds),
           pass_tds= ifelse(is.na(pass_tds), median(pass_tds, na.rm=TRUE), pass_tds),
           pass_int= ifelse(is.na(pass_int), median(pass_int, na.rm=TRUE), pass_int),
           rush_att= ifelse(is.na(rush_att), median(rush_att, na.rm=TRUE), rush_att),
           rush_yds= ifelse(is.na(rush_yds), median(rush_yds, na.rm=TRUE), rush_yds),
           rush_tds= ifelse(is.na(rush_tds), median(rush_tds, na.rm=TRUE), rush_tds),
           fumbles =  ifelse(is.na(fumbles), median(fumbles, na.rm=TRUE), fumbles),
           targets =  ifelse(is.na(targets), median(targets, na.rm=TRUE), targets),
           rec= ifelse(is.na(rec), median(rec, na.rm=TRUE), rec),
           rec_yds = ifelse(is.na(rec_yds), median(rec_yds, na.rm=TRUE), rec_yds),
           rec_tds = ifelse(is.na(rec_tds), median(rec_tds, na.rm=TRUE), rec_tds),
           return_tds= ifelse(is.na(return_tds), median(return_tds, na.rm=TRUE), return_tds),
           two_pts = ifelse(is.na(two_pts), median(two_pts, na.rm=TRUE), two_pts),
           fumbles_td= ifelse(is.na(fumbles_td), median(fumbles_td, na.rm=TRUE), fumbles_td)) %>% 
    data.frame()
  
  new_proj2 <- new_proj2 %>% 
    group_by(gsis_id, mfl_id, name, trim_name, season) %>% 
    summarise_at(vars(-c(analyst_id, position, team, pts)), 
                 funs(mean))
 
  # Impute NA with 0
  new_proj2$games[is.na(new_proj2$games)] <- 0 
  new_proj2[c("games","pass_att","pass_comp","pass_yds","pass_tds",
              "pass_int","rush_att","rush_yds","rush_tds","fumbles",
              "targets","rec","rec_yds","rec_tds","return_tds",
              "two_pts","fumbles_td")][is.na(
                new_proj2[,c("games","pass_att","pass_comp","pass_yds","pass_tds",
                             "pass_int","rush_att","rush_yds","rush_tds","fumbles",
                             "targets","rec","rec_yds","rec_tds","return_tds",
                             "two_pts","fumbles_td")])] <- 0
  
  new_proj2 <- merge(new_proj2,
                     players[,c("mfl_id","player_name","ff_position","trim_name")],
                     by = c("mfl_id","trim_name"))
  new_proj2 <- unique(new_proj2)
  new_proj2 <- new_proj2[new_proj2$ff_position %in% c("QB","RB","WR","TE","K","DST"),]
  
  names(new_proj2)[names(new_proj2) == "ff_position"] <- "position"
  new_proj2$player_name <- NULL
  new_proj2$exp <- new_proj2$season - new_proj2$draft_year
  
  write.csv(new_proj2, "Data/all_aggregated_projections.csv", row.names = FALSE)
}