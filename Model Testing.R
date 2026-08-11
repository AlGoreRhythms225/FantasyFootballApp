
model_testing <- function(mod_type) {

# Load Data
adp <- read.csv("Data/adp.csv", stringsAsFactors = FALSE)
players <- read.csv("Data/master_nfl_player_list.csv", stringsAsFactors = FALSE)
projections <- read.csv("Data/all_aggregated_projections.csv", stringsAsFactors = FALSE)
pbp_stats <- read.csv("Data/season_pbp_stats.csv", stringsAsFactors = FALSE)
scoring <- read.csv("Data/scoring.csv", stringsAsFactors = FALSE)


# Generate Previous Year Fantasy Points
pbp_stats$prev_season <- pbp_stats$season
pbp_stats$season <- pbp_stats$season + 1
match_headers <- intersect(names(pbp_stats),names(scoring))
proj <- as.data.frame(mapply("*",pbp_stats[match_headers],
                             scoring[match_headers]))
proj[is.na(proj)] <- 0
proj$pts <- rowSums(proj)
pbp_stats$pts <- proj$pts
pbp_stats <- pbp_stats[,!names(pbp_stats) %in% c(match_headers)]
names(pbp_stats)[names(pbp_stats) == "pts"] <- "prev_yr_pts"


# Generate Current Projected Fantasy Points
match_headers <- intersect(names(projections),names(scoring))
proj <- as.data.frame(mapply("*",projections[match_headers],
                             scoring[match_headers]))
proj[is.na(proj)] <- 0
proj$pts <- rowSums(proj)
projections$pts <- proj$pts
projections <- projections[,!names(projections) %in% c(match_headers)]
projections <- projections %>% 
  select(season, gsis_id, player_name, position, draft_year, pts)


# Merge all data sets
final_df <- merge(projections,
                  pbp_stats,
                  by = c("gsis_id","season"),
                  all.x = TRUE)
final_df <- merge(final_df,
                  pbp_stats[,c("gsis_id","prev_season","prev_yr_pts")],
                  by.x = c("gsis_id","season"),
                  by.y = c("gsis_id","prev_season"),
                  all.x = TRUE)
names(final_df)[names(final_df)=="pts"] <- "proj_pts"
names(final_df)[names(final_df)=="prev_yr_pts.x"] <- "prev_yr_pts"
names(final_df)[names(final_df)=="prev_yr_pts.y"] <- "actual_pts"

final_df <- final_df[final_df$position %in% c("QB","RB","WR","TE"),]
final_df[is.na(final_df)] <- 0
final_df$years_exp <- final_df$season - final_df$draft_year
final_df$draft_year <- NULL
final_df$years_exp <- NULL

# Remove high variance 
final_df <- final_df[abs(final_df$actual_pts - final_df$proj_pts)<100,]

# TRAIN MODELS
ctrl <- trainControl(method = "repeatedcv",
                     number = 5,
                     repeats = 2,
                     savePred = T)

# Remove 2019 datas
final_df_curr <- final_df[final_df$season == season,]
final_df_train <- final_df[final_df$season != season,]

### QB Experienced ###
# Run RF to get non-neg Features

for (pos in unique(final_df_train$position)) {
  
  model_df <- final_df_train[final_df_train$position==pos & 
                               final_df_train$prev_yr_pts != 0 & 
                               final_df_train$sum_yds_dvoa != 0,]
  
  rf <- randomForest(actual_pts ~ .,
                     data = model_df[,!(names(model_df) %in% 
                                          c("gsis_id","prev_season","season","player_name","position"))],
                     ntree = 100,
                     type = "RMSE",
                     importance = TRUE)
  
  imp <- importance(rf, type=1)
  visualize_rf_imp(rf, imp, pos)
  featureImportance <- data.frame(Feature=row.names(imp), 
                                  Importance=imp[,1])
  non_neg_imp <- featureImportance %>% 
    filter(Importance > 1) %>% 
    arrange(-Importance)
  
  pts <- model_df[,c("gsis_id","season","player_name","position","actual_pts")]
  model_df <- model_df[,names(model_df) %in% non_neg_imp$Feature]
  model_df <- cbind(model_df, pts)
  
  train_nbr <- createDataPartition(model_df$actual_pts,
                                   p=0.7, 
                                   list=FALSE)
  train_set <- model_df[train_nbr,!(names(model_df) %in% 
                                      c("gsis_id","season","prev_season","player_name","position"))]
  test_set <- model_df[-train_nbr,!(names(model_df) %in% 
                                      c("gsis_id","season","prev_season","player_name","position"))]
  
  for (m in c("rf","bridge","blassoAveraged","parRF","glmboost",
              "enet","lmStepAIC","qrf", "ridge","rqlasso","bagEarth","BstLm")) {
    print(paste0("Testing ",m," model for ",pos,"'s..."))
    
    mod_rf <- train(actual_pts ~ .,
                    data=train_set[,!(names(train_set) %in% c("gsis_id","season","player_name","position"))],
                    method=m,
                    trControl = ctrl,
                    metric="RMSE")
    
    test_set$prediction <- predict(mod_rf, test_set)
    test_set$mod_rmse <- (test_set$prediction - test_set$actual_pts)^2
    test_set$proj_rmse <- (test_set$proj_pts - test_set$actual_pts)^2
    
    # Create data frame to save results
    tmp_results <- data.frame(time_stamp = as.POSIXlt(Sys.time()),
                              caret_model = mod_rf$method,
                              model_desc = mod_rf$modelInfo$label,
                              position = pos,
                              mod_rmse = sqrt(sum(test_set$mod_rmse)/nrow(test_set)),
                              proj_rmse = sqrt(sum(test_set$proj_rmse)/nrow(test_set)))
    
    tryCatch(if (exists("mod_results")==FALSE) {
      mod_results <- tmp_results
    } else {
      mod_results <- rbind(mod_results, tmp_results)
    },error=function(e){cat("ERROR:",conditionMessage(e),"\n")})
    
  }
  
}

mod_summary <- mod_results %>% 
  group_by(position, model_desc, caret_model) %>% 
  summarise(mod_rmse = sum(mod_rmse),
            proj_rmse = sum(proj_rmse)) %>% 
  mutate(improvement = ((proj_rmse - mod_rmse)/proj_rmse)*100) %>%
  group_by(position) %>% 
  summarise(best_mod = max(improvement), model_name = caret_model[which(improvement == max(improvement))])

write.csv(mod_summary, "model_summary.csv", row.names = FALSE)
write.csv(mod_results, "model_results.csv", row.names = FALSE)

}