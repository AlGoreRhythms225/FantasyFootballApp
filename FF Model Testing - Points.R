rm(list=ls())

library(dplyr)
library(caret)
library(ggplot2)
library(randomForest)
library(reshape2)
library(ggthemes)
library(mclust)
library(nflreadr)
library(nflfastR)
library(stringr)
library(Hmisc)
library(xgboost)
library(ParBayesianOptimization)
library(doParallel)

set.seed(121719)
season <- 2024

# Read files 
future::plan("multisession")
players <- read.csv("Data/players.csv", stringsAsFactors = FALSE)
pbp_stats <- read.csv("Data/season_pbp_stats.csv", stringsAsFactors = FALSE)
scoring <- read.csv("Data/scoring.csv", stringsAsFactors = FALSE)
positions <- read.csv("Data/positions.csv", stringsAsFactors = FALSE)
depth_charts <- load_depth_charts(2001:2023)
rosters <- fast_scraper_roster(2001:2024)
projections <- read.csv(paste0(season,"/",season,"_current_year_projections.csv"), stringsAsFactors = FALSE)
historical_proj <- read.csv("Data/all_aggregated_projections.csv", stringsAsFactors = FALSE)
coach_stats <- read.csv("Data/coach_stats.csv", stringsAsFactors = FALSE)

# Note - projections are only used to "predict" the current year's depth chart
# Use this if you don't have the current year projections as its own df
projections <- historical_proj[historical_proj$season == season,]

## Trim depth charts
# Number of starts per season, ignoring some special teams positions
depth_charts2 <- depth_charts %>% 
  filter(depth_team == 1, 
         !(position %in% c("KR","PR","UK","LS"))) %>% 
  select(season,gsis_id,week) %>% 
  unique() %>% 
  group_by(season, gsis_id) %>% 
  summarise(nbr_starts = n()) %>%
  ungroup() 
  
# Start of season depth chart
depth_charts <- depth_charts %>% 
  filter(week==1, 
         !(position %in% c("KR","PR","UK","LS"))) %>% 
  group_by(season, gsis_id, position) %>% 
  summarise(depth_chart_nbr = min(depth_team))

depth_charts <- merge(depth_charts,
                      depth_charts2,
                      by = c("gsis_id","season"),
                      all.x = TRUE)
depth_charts$nbr_starts[is.na(depth_charts$nbr_starts)] <- 0
rm(depth_charts2)

# pbp stats - create dataframe of previous year's data
pbp_prev_yr <- pbp_stats
pbp_prev_yr <- merge(pbp_prev_yr,
                     depth_charts,
                     by = c("gsis_id","season"))
pbp_prev_yr$season <- pbp_prev_yr$season + 1

# pbp stats - Calculate career stats per player
pbp_career <- pbp_prev_yr %>%
  select(-depth_chart_nbr, -position) %>% 
  group_by(gsis_id) %>% 
  tidyr::complete(season = seq.int(min(season),!!season, by = 1)) %>% 
  mutate_all(~replace(., is.na(.), 0)) %>% 
  mutate(across(c(where(is.numeric), -season),cumsum)) %>% 
  ungroup()


# Re-add metric calcs for career
pbp_career$yds_voa_pp <- ifelse((pbp_career$dropbacks + pbp_career$rush_att + pbp_career$targets) == 0,0,
                                  (pbp_career$yds_voa/(pbp_career$dropbacks + pbp_career$rush_att + pbp_career$targets)))
pbp_career$yds_dvoa_pp <- ifelse((pbp_career$dropbacks + pbp_career$rush_att + pbp_career$targets) == 0,0,
                                   (pbp_career$yds_dvoa/(pbp_career$dropbacks + pbp_career$rush_att + pbp_career$targets)))
pbp_career$ydnorm_voa_pp <- ifelse((pbp_career$dropbacks + pbp_career$rush_att + pbp_career$targets) == 0,0,
                                     (pbp_career$ydnorm_voa/(pbp_career$dropbacks + pbp_career$rush_att + pbp_career$targets)))
pbp_career$ydnorm_dvoa_pp <- ifelse((pbp_career$dropbacks + pbp_career$rush_att + pbp_career$targets) == 0,0,
                                      (pbp_career$ydnorm_dvoa/(pbp_career$dropbacks + pbp_career$rush_att + pbp_career$targets)))
pbp_career$cpoe <- ifelse(pbp_career$pass_att == 0, 0, (pbp_career$cpoe / pbp_career$pass_att))
pbp_career$aDOT <- ifelse((pbp_career$pass_att + pbp_career$targets) == 0,0,
                            pbp_career$air_yards / (pbp_career$pass_att +
                                                        pbp_career$targets))
pbp_career$yds_per_rush <- ifelse(pbp_career$rush_att == 0,0,
                                    pbp_career$rush_yds / pbp_career$rush_att)
pbp_career$yds_per_rec <- ifelse(pbp_career$rec == 0,0,
                                   pbp_career$rec_yds / pbp_career$rec)
pbp_career$rec_per_target <- ifelse(pbp_career$targets == 0,0,
                                      pbp_career$rec / pbp_career$targets)
pbp_career$yac_per_rec <- ifelse(pbp_career$rec == 0,0,
                                   pbp_career$yac / pbp_career$rec)
pbp_career$pass_comp_perc <- ifelse(pbp_career$pass_att == 0,0,
                                      pbp_career$pass_comp / pbp_career$pass_att)
pbp_career$epa_per_play <- ifelse(pbp_career$pass_att + pbp_career$rec + pbp_career$rush_att == 0,0,
                                  pbp_career$epa / (pbp_career$pass_att + pbp_career$rec + pbp_career$rush_att))

# Add career prefix to all columns in pbp_career
names(pbp_career)[!(names(pbp_career) %in% c('gsis_id','season'))] <- paste0('career_',
                                                  names(pbp_career)[!(names(pbp_career) 
                                                                      %in% c('gsis_id','season'))])


# Add prev_yr prefix to all columns in pbp_stats
names(pbp_prev_yr)[!(names(pbp_prev_yr) %in% c('gsis_id','season'))] <- paste0('prev_yr_',
                                                  names(pbp_prev_yr)[!(names(pbp_prev_yr) 
                                                                       %in% c('gsis_id','season'))])

# Add actual prefix to all columns in pbp_stats
names(pbp_stats)[!(names(pbp_stats) %in% c('gsis_id','season','position'))] <- paste0('actual_',
                                                  names(pbp_stats)[!(names(pbp_stats) %in% 
                                                                       c('gsis_id','season','player_name','ff_position'))])

# Get Actual fantasy points
match_headers <- intersect(names(pbp_stats),paste0("actual_",names(scoring)))
proj <- as.data.frame(mapply("*",pbp_stats[match_headers],
                             scoring[gsub("actual_","",match_headers)]))
proj[is.na(proj)] <- 0
proj$pts <- rowSums(proj)
pbp_stats$actual_fantasy_pts <- proj$pts
rm(proj)

# final tbl = prev year stats + career stats merge
final_tbl <- merge(pbp_stats,
                   pbp_prev_yr,
                   by = c("gsis_id","season"),
                   all.x = TRUE)

# Bring in actual_pts
final_tbl <- merge(final_tbl,
                   pbp_career,
                   by = c("gsis_id", "season"),
                   all.x = TRUE)

# Rosters, Depth Chart, Projections
final_tbl <- merge(final_tbl,
                    depth_charts[,c("gsis_id","season","depth_chart_nbr")],
                    by = c("gsis_id","season"))

final_tbl <- merge(final_tbl,
                   rosters[,c("season","gsis_id","team","position","birth_date","height","weight")],
                   by = c("gsis_id","season"))

final_tbl$height <- as.numeric(final_tbl$height)
final_tbl$weight <- as.numeric(final_tbl$weight)
final_tbl$age <- as.numeric((as.Date(paste0(final_tbl$season,"-09-01")) - final_tbl$birth_date)/365)
final_tbl$birth_date <- NULL

## create separate table for projections
# Get projected fantasy points
match_headers <- intersect(names(historical_proj),names(scoring))
proj <- as.data.frame(mapply("*",historical_proj[match_headers],
                             scoring[match_headers]))
proj[is.na(proj)] <- 0
proj$pts <- rowSums(proj)
historical_proj$proj_fantasy_pts <- proj$pts
rm(proj)

# Create new final table for projections
minyear <- min(historical_proj$season)
final_tbl_proj <- merge(final_tbl[final_tbl$season >= minyear,],
                        historical_proj[,c("gsis_id","season","proj_fantasy_pts")],
                        by = c("gsis_id", "season"),
                        all.x = TRUE)

#### Bring in current year roster ####
current_rosters <- fast_scraper_roster(season)

current_tbl <- merge(current_rosters[,c("season","gsis_id")],
                     pbp_prev_yr,
                     by = c("gsis_id","season"),
                     all.x = TRUE)

current_tbl <- merge(current_tbl,
                     pbp_career,
                     by = c("gsis_id", "season"),
                     all.x = TRUE)

## Add in projected depth chart
# current_year_depth <- merge(projections,
#                             players[,c("gsis_id","mfl_id")],
#                             by.x = "player_id",
#                             by.y = "mfl_id",
#                            all.x = TRUE)
current_year_depth <- merge(projections,
                            players[,c("gsis_id","mfl_id","team")],
                            by = "mfl_id",
                            all.x = TRUE,
                            suffixes = c("",".y"))
current_year_depth$gsis_id.y <- NULL

current_year_depth <- current_year_depth %>% 
  filter(gsis_id != '0') %>% 
  group_by(position, team) %>% 
  mutate(depth_chart_nbr = rank(-proj_fantasy_pts, ties.method = "first")) %>% 
  rename(proj_fantasy_pts = proj_fantasy_pts) %>% 
  select(gsis_id, position, team, depth_chart_nbr, proj_fantasy_pts) %>% 
  ungroup()


# Merge Current Year Depth Chart with Current Table
current_tbl <- merge(current_tbl,
                     current_year_depth,
                     by = "gsis_id")
rm(current_year_depth)
current_tbl$season <- season

# Add roster information
# Took team and position out of rosters due to duplication
current_tbl <- merge(current_tbl,
                   as.data.frame(rosters[,c("season","gsis_id","birth_date","height","weight")]),
                   by = c("gsis_id", "season"))

# Add height, weight, age to current_tbl
current_tbl$height <- as.numeric(current_tbl$height)
current_tbl$weight <- as.numeric(current_tbl$weight)
current_tbl$age <- as.numeric((as.Date(paste0(current_tbl$season,"-09-01")) - current_tbl$birth_date)/365)
current_tbl$birth_date <- NULL


# Add in draft information 
# current_tbl <- merge(current_tbl,
#                      players,
#                      by = "gsis_id",
#                      all.x = TRUE)
# current_tbl

# Remove unneeded columns in final table, replace NA with 0
final_tbl <- final_tbl %>% 
  mutate_all(~replace(., is.na(.), 0))

current_tbl <- current_tbl %>% 
  mutate_all(~replace(., is.na(.), 0))

final_tbl_proj <- final_tbl_proj %>% 
  mutate_all(~replace(., is.na(.), 0))

# Take out the first 5 years for more accurate career metrics
final_tbl <- final_tbl[final_tbl$season>2005,]
#final_tbl$season <- as.factor(final_tbl$season)
#final_tbl_proj$season <- as.factor(final_tbl_proj$season)
final_tbl$depth_chart_nbr <- as.factor(final_tbl$depth_chart_nbr)
final_tbl_proj$depth_chart_nbr <- as.factor(final_tbl_proj$depth_chart_nbr)

# Write to csv
write.csv(final_tbl %>% 
            select(!(starts_with("actual")),"actual_fantasy_pts"), 
          paste0(season,"/final_training_tbl.csv"), 
          row.names = FALSE)
write.csv(final_tbl_proj %>% 
            select(!(starts_with("actual")),"actual_fantasy_pts"), 
          paste0(season,"/final_training_tbl_proj.csv"), 
          row.names = FALSE)
write.csv(current_tbl, paste0(season, "/final_current_season_tbl.csv"), row.names = FALSE)

#### CREATE MODEL - No Kickers & DST ####

# Train control
ctrl <- trainControl(method = "repeatedcv",
                     number = 5,
                     repeats = 2,
                     savePred = T)

#### PREDICT OVERALL FANTASY POINTS BY POSITION ####
seasons <- unique(final_tbl_proj$season)
#for (m in c("glmboost","rf","leapForward","bayesglm", "treebag", "RRF", "svmLinear2")) {
for (m in c("svmLinear2","RRF")) {
    for (filter_position in c("QB","RB","WR","TE")) {
    for (i in seasons) {
      
      target_var <- "actual_fantasy_pts"
      if (filter_position == "QB") {
        #filter_position <- c("QB")
        features <- c("gsis_id","season","depth_chart_nbr", "team", "height", "weight", "age",
                      "prev_yr_pass_att", "prev_yr_pass_comp", "prev_yr_pass_yds", "prev_yr_pass_tds",
                      "prev_yr_pass_int", "prev_yr_fumbles", "prev_yr_yac", "prev_yr_air_yards", "prev_yr_yds_dvoa",
                      "prev_yr_ydnorm_dvoa", "prev_yr_yds_voa", "prev_yr_ydnorm_voa", "prev_yr_epa", 
                      "prev_yr_cpoe", "prev_yr_wpa", "prev_yr_dropbacks", "prev_yr_shotgun_formations", 
                      "prev_yr_no_huddle_plays", "prev_yr_times_hit", "prev_yr_times_sacked", 
                      "prev_yr_first_downs", "prev_yr_rush_att", "prev_yr_rush_yds", "prev_yr_rush_tds",
                      "prev_yr_yds_voa_pp", "prev_yr_yds_dvoa_pp", "prev_yr_ydnorm_voa_pp", 
                      "prev_yr_ydnorm_dvoa_pp", "prev_yr_aDOT", "prev_yr_yds_per_rush", "prev_yr_yac_per_rec", 
                      "prev_yr_pass_comp_perc", "prev_yr_games", "prev_yr_depth_chart_nbr", "prev_yr_nbr_starts",
                      "career_pass_att", "career_pass_comp", "career_pass_yds", "career_pass_tds",
                      "career_pass_int", "career_fumbles", "career_yac", "career_air_yards", "career_yds_dvoa",
                      "career_ydnorm_dvoa", "career_yds_voa", "career_ydnorm_voa", "career_epa", 
                      "career_cpoe", "career_wpa", "career_dropbacks", "career_shotgun_formations", 
                      "career_no_huddle_plays", "career_times_hit", "career_times_sacked", 
                      "career_first_downs", "career_rush_att", "career_rush_yds", "career_rush_tds",
                      "career_yds_voa_pp", "career_yds_dvoa_pp", "career_ydnorm_voa_pp", 
                      "career_ydnorm_dvoa_pp", "career_aDOT", "career_yds_per_rush", "career_yac_per_rec", 
                      "career_pass_comp_perc", "career_games", "career_nbr_starts") 
      } else {
        features <- c("gsis_id","season","depth_chart_nbr", "team", "height", "weight", "age",
                      "prev_yr_fumbles", "prev_yr_yac", "prev_yr_air_yards", "prev_yr_yds_dvoa",
                      "prev_yr_ydnorm_dvoa", "prev_yr_yds_voa", "prev_yr_ydnorm_voa", "prev_yr_epa", 
                      "prev_yr_cpoe", "prev_yr_wpa", "prev_yr_first_downs", "prev_yr_rush_att", 
                      "prev_yr_rush_yds", "prev_yr_rush_tds","prev_yr_yds_voa_pp", "prev_yr_yds_dvoa_pp",
                      "prev_yr_ydnorm_voa_pp", "prev_yr_ydnorm_dvoa_pp", "prev_yr_yds_per_rush", 
                      "prev_yr_yac_per_rec", "prev_yr_games", "prev_yr_depth_chart_nbr", "prev_yr_nbr_starts",
                      "career_fumbles", "career_yac", "career_air_yards", "career_yds_dvoa",
                      "career_ydnorm_dvoa", "career_yds_voa", "career_ydnorm_voa", "career_epa", 
                      "career_cpoe", "career_wpa", "career_first_downs", "career_rush_att", 
                      "career_rush_yds", "career_rush_tds","career_yds_voa_pp", "career_yds_dvoa_pp",
                      "career_ydnorm_voa_pp", "career_ydnorm_dvoa_pp", "career_yds_per_rush", 
                      "career_yac_per_rec", "career_games", "career_nbr_starts")
      }
      features_proj <- append(features, "proj_fantasy_pts")
      
      print(paste0("Predicting ",filter_position," pts for the ",i," season... model:",m))
      
      ## Take the variables above and split into train and test dataframe
      train_set <- final_tbl_proj[!(final_tbl_proj$season == i & 
                                      final_tbl_proj$position %in% filter_position),
                                  names(final_tbl_proj) %in% features_proj]
      train_set$target_var <- final_tbl_proj[!(final_tbl_proj$season == i & 
                                                 final_tbl_proj$position %in% filter_position),
                                             names(final_tbl_proj) %in% target_var]
      test_set <- final_tbl_proj[(final_tbl_proj$season == i & 
                                    final_tbl_proj$position %in% filter_position),
                                 names(final_tbl_proj) %in% features_proj]
      test_set$target_var <- final_tbl_proj[(final_tbl_proj$season == i & 
                                               final_tbl_proj$position %in% filter_position),
                                            names(final_tbl_proj) %in% target_var]
      
      # Remove outliers
      train_set <- train_set[abs(train_set$proj_fantasy_pts - train_set$target_var)<150,]
      
      # Modelling
      mod_rf <- train(target_var ~ .,
                      data=train_set[,!colnames(train_set) %in% c("gsis_id","season")],
                      #                      data=test_set[,!colnames(train_set) %in% c("gsis_id","season")],
                      method=m,
                      trControl = ctrl,
                      metric="RMSE")
      
      predicted_var <- predict(mod_rf, test_set)
      test_set$predicted_var <- predicted_var
      test_set$predicted_var <- ifelse(test_set$predicted_var<0,0,test_set$predicted_var)
      pred_rmse <- RMSE(test_set$predicted_var, test_set$target_var)
      proj_rmse <- RMSE(test_set$proj_fantasy_pts, test_set$target_var)
      
      
      # Create data frame to save results
      tmp_results <- data.frame(train_type = 'RMSE',
                                time_stamp = as.POSIXlt(Sys.time()),
                                caret_model = mod_rf$method,
                                model_desc = mod_rf$modelInfo$label,
                                position = filter_position,
                                season = i,
                                pred_rmse = pred_rmse,
                                proj_rmse = proj_rmse)
      
      tmp_model_details <- test_set %>% 
        dplyr::select(gsis_id, season, proj_fantasy_pts, predicted_var, target_var) %>%
        rename(actual_fantasy_pts = target_var) %>% 
        mutate(caret_model = mod_rf$method)
      
      tryCatch(if (exists("model_results")==FALSE) {
        model_results <- tmp_results
      } else {
        model_results <- rbind(model_results, tmp_results)
      },error=function(e){cat("ERROR:",conditionMessage(e),"\n")})
      
      tryCatch(if (exists("model_details")==FALSE) {
        model_details <- tmp_model_details
      } else {
        model_details <- rbind(model_details, tmp_model_details)
      },error=function(e){cat("ERROR:",conditionMessage(e),"\n")})
      
      write.csv(model_details, paste0(season,"/model_details.csv"), row.names = FALSE)
      write.csv(model_results, paste0(season,"/model_summary.csv"), row.names = FALSE)
    }
  }
}
write.csv(current_tbl, paste0(season, "/final_current_season_tbl_preds.csv"), row.names = FALSE)



#### XGBOOST
# View accuracy against test set
pred <- predict(fit_tuned, x_test)
test_final$pred <- pred




#### XGBOOST MODELLING - predict all scoring columns ####
export_file <- merge(current_tbl,
                     players[,c("gsis_id","player_name")],
                     by = "gsis_id",
                     all.x = TRUE)
write.csv(current_tbl %>% 
            select(gsis_id, ))


