## This is the master script to gather all data and export results for the current year ##
rm(list=ls())

## Run this every year
 library(remotes)
 remotes::install_github("FantasyFootballAnalytics/ffanalytics")

#library(nflscrapR)
library(nflfastR)
library(nflreadr)
library(dplyr)
library(caret)
library(ffanalytics)
library(stringdist)
library(RCurl)
library(XML)
library(httr)
library(rvest)
library(tidyr)
library(reshape2)
library(lubridate)
library(jsonlite)
#library(sqldf)
library(stringr)
library(ggplot2)
library(readr)
library(RSQLite)
library(DBI)
library(gsisdecoder)
library(mclust)
library(ggthemes)


# Inputs & Functions
season <- 2025
source("Fantasy Football Functions.R")
source("Combine Projections.R")
source("ADP Scrape.R")
source("PBP Stats.R")

# Gather Previous Season PBP Data & Update Rosters
update_db(dbdir = "Data")
#source("Create Master Roster List.R") - this was the old way of merging
source("Update Master Roster.R")

# Get Current Season Data
scrape_ffa(season)
adp_scrape(season)
pbp_stats()
combine_projections(season)
#model_testing(model_type = c("parRF"))

# Load Data
adp <- read.csv("Data/adp.csv", stringsAsFactors = FALSE)
players <- read.csv("Data/players.csv", stringsAsFactors = FALSE)
projections <- read.csv("Data/all_aggregated_projections.csv", stringsAsFactors = FALSE)
pbp_stats <- read.csv("Data/season_pbp_stats.csv", stringsAsFactors = FALSE)
scoring <- read.csv("Data/scoring.csv", stringsAsFactors = FALSE)
predictions <- read.csv(paste0(season,"/final_predictions_",season,".csv"), stringsAsFactors = FALSE)

#### Use ffanalytics to get current year projections instead
current_year_proj <- projections_table(scrape_data(src = c("CBS", "ESPN", "FantasyPros", "FFToday", 
                                                           "NumberFire", "Yahoo"),
                                                   pos = c("QB","RB","WR","TE","DST","K"), 
                                                   season = season, 
                                                   week = 0))
current_year_proj <- current_year_proj %>% 
  add_player_info() %>% 
  add_adp(sources = c("FFC","CBS","MFL")) %>%
  add_ecr() %>% 
  add_aav(sources = c("FFC", "CBS", "MFL", "NFL")) %>%  #c("RTS", "CBS", "Yahoo", "NFL", "FFC", "MFL"))
  mutate(ffa_name = paste0(first_name," ",last_name))

# Merge to players df for gsis_id
current_year_proj <- merge(current_year_proj[current_year_proj$avg_type == 'robust',],
                           players[,c("mfl_id","gsis_id","player_name")],
                           by.x = "id",
                           by.y = "mfl_id",
                           all.x = TRUE)
current_year_proj$player_name <- ifelse(is.na(current_year_proj$player_name),
                                        current_year_proj$ffa_name,
                                        current_year_proj$player_name)
current_year_proj$position <- ifelse(is.na(current_year_proj$pos),
                                     current_year_proj$position,
                                     current_year_proj$pos)


# Bring in predictions (comment out if predictions are not complete)
# predictions <- predictions %>% 
#   select(gsis_id, pred_fantasy_pts) %>% 
#   group_by(gsis_id) %>% 
#   summarise(pred_fantasy_pts = mean(pred_fantasy_pts)) %>% 
#   ungroup()
# 
# 
# current_year_proj <- merge(current_year_proj,
#                            predictions[,c("gsis_id","pred_fantasy_pts")],
#                            by = "gsis_id",
#                            all.x = TRUE)
# current_year_proj <- current_year_proj %>% 
#   rename(predicted_pts = pred_fantasy_pts) %>% 
#   mutate(predicted_pts = coalesce(predicted_pts, points))

# Make predicted points = avg points for now
current_year_proj$predicted_pts <- current_year_proj$points


# Adding ADP in (remove if firewall working)
#current_year_proj$player_name <- clean_player_names(current_year_proj$player_name)
#current_year_proj$trim_name <- create_trim_name_col(current_year_proj$player_name)
#current_year_proj <- merge(current_year_proj,
                           # adp[,c("trim_name","adp","stdev")],
                           # by = c("trim_name"),
                           # all.x = TRUE) 

# Reduce number of columns needed
current_year_proj <- current_year_proj %>% 
  select(id, player_name, position, team, points, predicted_pts, floor, ceiling, adp, adp_sd, aav)

colnames(current_year_proj) <- c("player_id", "name", "position", "team", "avg_proj",
                                 "predicted_pts","min_proj","max_proj","adp","adp_sd", 
                                 "avg_auction_value")

# Impute missing ADP & ADP st dev
max_adp <- max(current_year_proj$adp[!is.na(current_year_proj$adp)])
current_year_proj$adp[is.na(current_year_proj$adp)] <- max_adp
current_year_proj$adp_sd[is.na(current_year_proj$adp_sd)] <- 20

# Add Tiers & rankings
for (p in c("QB","RB","WR","TE","DST","K")) {
  cluster <- Mclust(current_year_proj$predicted_pts[current_year_proj$position==p], G=14)
  current_year_proj$tier[current_year_proj$position==p] <- cluster$classification
}


current_year_proj$overall_rank <- rank(-current_year_proj$predicted_pts)
current_year_proj <- current_year_proj %>% 
  group_by(position) %>% 
  mutate(pos_rank = rank(-predicted_pts, ties.method = "first")) %>% 
  data.frame()

write.csv(current_year_proj, paste0(season,"/",season,"_trimmed_model_projections_",format(Sys.Date(),"%m%d%Y"),
                                    ".csv"),row.names = FALSE)
write.csv(current_year_proj, paste0(season,"/",season,"_current_year_projections.csv"),row.names = FALSE)


# Gold Mining Graphs

for (p in c("QB","RB","WR","TE","DST","K")) {
  gg_data <- current_year_proj[current_year_proj$position==p & current_year_proj$pos_rank<61,]
  
  xlimit <- ifelse(p=="QB",10*ceiling(max(gg_data$predicted_pts)/10) + 150,
                   ifelse(p=="RB",10*ceiling(max(gg_data$predicted_pts)/10) + 125,
                          10*ceiling(max(gg_data$predicted_pts)/10)+50))
  
  cluster <- Mclust(gg_data$predicted_pts, G=7)
  gg_data$tier <- cluster$classification
  gg_data$name_lbl <- pmax(gg_data$max_proj, gg_data$predicted_pts)
  vor <- ifelse(p=="TE",8,ifelse(p=="WR",36,ifelse(p=="RB",37,ifelse(p=="QB",10,1))))
  
  ggplot(gg_data, 
         aes(x=predicted_pts, y=pos_rank, color=factor(tier))) +
    geom_errorbarh(aes(xmin=min_proj,xmax=max_proj),height=.3)+
    geom_point(size=5,color="white")+
    geom_text(aes(x=predicted_pts,label=round(predicted_pts,0)),size=3,show.legend = FALSE)+
    geom_text(aes(x=name_lbl, label=name),
              hjust=-0.2, angle=(0), size=3,show.legend = FALSE)+
    geom_hline(yintercept = vor+0.5, linetype="dashed") +
    geom_text(aes(0,vor, label = "VOR Baseline", vjust = -0.5), size=3, color="black") +
    theme_minimal()+
    theme(legend.position = c(0.95, 0.1)) + 
    scale_y_reverse()+
    ylab("Rank") + 
    xlab(paste0(p," - Predicted Points Compared to Projections")) +
    coord_cartesian(xlim =c(0,xlimit))+
    scale_color_tableau()
  
  ggsave(paste0(season,"/",p," Gold Mining ",Sys.Date(),".png"),
         width = 25, height = 20, units = "cm", dpi = 300)
  
}


