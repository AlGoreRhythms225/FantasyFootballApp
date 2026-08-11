
#### add_play_by_play_data ####
# Pull in new play by play data using nflscrapr
add_play_by_play_data <- function(season) {
  print(paste0("Checking for ",season - 1," Play by Play Data..."))
  pbp_old <- read.csv("play_data.csv", stringsAsFactors = FALSE)
  if (nrow(pbp_old[pbp_old$season == (season-1),]) > 0) {
    print(paste0("Data for ",season - 1," season has already been scraped..."))  
  } else {
    print(paste0("Scraping Play by Play Data for ",season - 1," season..."))
    pbp_new <- scrape_season_play_by_play(season - 1)
    
    # Match column structure from old to new
    names(pbp_new) <- tolower(names(pbp_new))
    names(pbp_new)[names(pbp_new) == "date"] <- "game_date"
    names(pbp_new)[names(pbp_new) == "yards.gained"] <- "yards_gained"
    names(pbp_new)[names(pbp_new) == "challenge.replay"] <- "challenge_replay"
    names(pbp_new)[names(pbp_new) == "accepted.penalty"] <- "accepted_penalty"
    pbp_new$play_id <- NULL
    
    # Combine old and new
    play_data <- plyr::rbind.fill(pbp_new,pbp_old)
    rm(pbp_new, pbp_old)
    
    print(paste0("Cleaning Play by Play Data for ",season - 1," season..."))
    
    # Clean
    play_data$hometeam[play_data$hometeam == "LA"]  <- "LAR"
    play_data$awayteam[play_data$awayteam == "LA"]  <- "LAR"
    play_data$game_date <- as.Date(play_data$game_date,"%Y-%m-%d")
    play_data$playtype <- ifelse(play_data$playtype=="Sack",
                                 "Pass",
                                 play_data$playtype)
    play_data$spike <- ifelse(play_data$playtype=="Spike",
                              1,
                              0)
    play_data$passoutcome <- ifelse(play_data$playtype=="Spike",
                                    "Spike",
                                    play_data$passoutcome)
    play_data$playtype <- ifelse(play_data$playtype=="Spike",
                                 "Pass",
                                 play_data$playtype)
    
    write.csv(play_data,"play_data.csv",row.names = FALSE)
  }
}

# Pull in new play by play data using nflscrapr
add_pbp_fastr_data <- function(season) {
  print(paste0("Checking for ",season - 1," Play by Play Data..."))
  pbp_old <- read.csv("fastR_pbp_data_all.csv", stringsAsFactors = FALSE)
  if (nrow(pbp_old[pbp_old$season == (season-1),]) > 0) {
    print(paste0("Data for ",season - 1," season has already been scraped..."))  
  } else {
    print(paste0("Scraping Play by Play Data for ",season - 1," season..."))
    pbp_new <- scrape_season_play_by_play(season - 1)
    
    # Match column structure from old to new
    names(pbp_new) <- tolower(names(pbp_new))
    names(pbp_new)[names(pbp_new) == "date"] <- "game_date"
    names(pbp_new)[names(pbp_new) == "yards.gained"] <- "yards_gained"
    names(pbp_new)[names(pbp_new) == "challenge.replay"] <- "challenge_replay"
    names(pbp_new)[names(pbp_new) == "accepted.penalty"] <- "accepted_penalty"
    pbp_new$play_id <- NULL
    
    # Combine old and new
    play_data <- plyr::rbind.fill(pbp_new,pbp_old)
    rm(pbp_new, pbp_old)
    
    print(paste0("Cleaning Play by Play Data for ",season - 1," season..."))
    
    # Clean
    play_data$hometeam[play_data$hometeam == "LA"]  <- "LAR"
    play_data$awayteam[play_data$awayteam == "LA"]  <- "LAR"
    play_data$game_date <- as.Date(play_data$game_date,"%Y-%m-%d")
    play_data$playtype <- ifelse(play_data$playtype=="Sack",
                                 "Pass",
                                 play_data$playtype)
    play_data$spike <- ifelse(play_data$playtype=="Spike",
                              1,
                              0)
    play_data$passoutcome <- ifelse(play_data$playtype=="Spike",
                                    "Spike",
                                    play_data$passoutcome)
    play_data$playtype <- ifelse(play_data$playtype=="Spike",
                                 "Pass",
                                 play_data$playtype)
    
    write.csv(play_data,"play_data.csv",row.names = FALSE)
  }
}




#### instr ####
instr <- function(str1,str2,startpos=1,n=1){
  aa=unlist(strsplit(substring(str1,startpos),str2))
  if(length(aa) < n+1 ) return(0);
  return(sum(nchar(aa[1:n])) + startpos+(n-1)*nchar(str2) )
}  

scrape_ffa <- function(season) {
  new_data <- scrape_data(src = c("CBS", "ESPN", "FantasyPros", "FFToday", 
                                  "NumberFire", "Yahoo"),
                          pos = c("QB","RB","WR","TE","DST","K"), 
                                  season = season, 
                                  week = 0)
  
  new_proj <- plyr::rbind.fill(new_data$QB,
                               new_data$RB,
                               new_data$WR,
                               new_data$TE,
                               new_data$DST,
                               new_data$K)
   # new_proj <- new_proj %>% 
   #   add_player_info()
  
  # Bring in players table to add gsis_id
  players <- read.csv("Data/players.csv", stringsAsFactors = FALSE)
  new_proj1 <- merge(new_proj[!is.na(new_proj$id),], 
                    players[,c("nfl_id","gsis_id","mfl_id","trim_name","draft_year",
                               "ff_position","player_name")],
                    by.x = "id",
                    by.y = "mfl_id",
                    all.x = TRUE)

  new_proj1$position <- ifelse(is.na(new_proj1$pos),
                               new_proj1$ff_position,
                               new_proj1$pos)
  
  ## Try to match unmatched players 
  new_proj2 <- plyr::rbind.fill(new_proj1[is.na(new_proj1$player_name),],
                                new_proj[is.na(new_proj$id),])
  
  # Use trim_name to find matches
  new_proj2$player_name <- ifelse(is.na(new_proj2$player),
                                  new_proj2$team,
                                  new_proj2$player)
  new_proj2$trim_name <- create_trim_name_col(new_proj2$player_name)
  new_proj2 <- new_proj2 %>% 
    select(-gsis_id, -draft_year, -ff_position, -nfl_id)
  new_proj2$position <- ifelse(new_proj2$data_src != "RTSports",
                               new_proj2$position,
                               ifelse(new_proj2$position=='2','WR',
                                      ifelse(new_proj2$position=='3','TE',
                                             ifelse(new_proj2$position=='1','RB',
                                                    ifelse(new_proj2$position=='4','K',
                                                           new_proj2$position)))))
  
  
  # Impute missing positions where they occur for other sources
  imputed_pos <- new_proj2 %>%
    filter(!is.na(position)) %>% 
    group_by(trim_name) %>% 
    mutate(new_position = ifelse(is.na(position),
                                 group_mode(position),
                                 position)) %>% 
    select(trim_name, new_position) %>% 
    unique()
  
  new_proj2 <- merge(new_proj2,
                     imputed_pos,
                     by = c("trim_name"),
                     all.x = TRUE)
  new_proj2$position <- new_proj2$new_position
  new_proj2$new_position <- NULL
  
  # Try to merge to players df, eliminate unmatched players
  new_proj2 <- merge(new_proj2,
                     players[,c("gsis_id","trim_name","position","draft_year",
                                "ff_position","nfl_id")],
                     by = c("trim_name","position"))
  
  new_proj2 <- new_proj2[new_proj2$draft_year > (season-20),]
  
  # Clean new_proj1 (df with matched players)
  new_proj1 <- new_proj1[!is.na(new_proj1$player_name),]
  new_proj1$position <- new_proj1$ff_position
  #new_proj1$name <- new_proj1$player_name
  
  # Combine files
  new_proj <- rbind(new_proj1, new_proj2)
  new_proj <- new_proj[!is.na(new_proj$player_name),]
  new_proj$position <- new_proj$ff_position
  new_proj$name <- new_proj$player_name
  
  # add missing columns
  if (length(names(new_proj)[names(new_proj)=='return_tds'])==0) {
    new_proj$return_tds <- NA
  }
  
  if (length(names(new_proj)[names(new_proj)=='two_pts'])==0) {
    new_proj$two_pts <- NA
  }
  
  # Export raw projections
  write.csv(new_proj, paste0(season,"/raw_projections_",season,".csv"),row.names = FALSE)
}

clean_player_name <- function(column_name) {
  column_name <- gsub("'","",column_name)
  column_name <- gsub("\\.","",column_name)
  column_name <- gsub("-","",column_name)
  column_name <- gsub(" IV","",column_name)
  column_name <- gsub(" III","",column_name)
  column_name <- gsub(" II","",column_name)
  column_name <- gsub(" Jr","",column_name)
  column_name <- gsub(" Sr","",column_name)
  return(column_name)
}

clean_trim_name <- function(trim_name_col, position_col) {
  trim_name_col[trim_name_col=="BENWATSON"] <- "BENJAMINWATSON"
  trim_name_col[trim_name_col=="MITCHTRUBISKY"] <- "MITCHELLTRUBISKY"
  trim_name_col[trim_name_col=="WILLFULLERV"] <- "WILLFULLER"
  trim_name_col[trim_name_col=="RYANGRIFFIN" & position_col=="TE"] <- "RYANGRIFFINTE"
  trim_name_col[trim_name_col=="CHRISTHOMPSON" & position_col=="RB"] <- "CHRISTHOMPSONRB"
  trim_name_col[trim_name_col=="ALEXANDERARMAH"] <- "ALEXARMAH"
  trim_name_col[trim_name_col=="BUCKYHODGES"] <- "TEMUCHINHODGES"
  trim_name_col[trim_name_col=="CHARLESJOHNSON"] <- "CHARLESDJOHNSON"
  trim_name_col[trim_name_col=="DANVITALE"] <- "DANNYVITALE"
  trim_name_col[trim_name_col=="CEDRICKWILSON"] <- "CEDWILSON"
  trim_name_col[trim_name_col=="DAVIDWILLIAMS"] <- "DAVEWILLIAMS"
  trim_name_col[trim_name_col=="JEFFERYWILSON"] <- "JEFFWILSON"
  trim_name_col[trim_name_col=="JOSHUAPERKINS"] <- "JOSHPERKINS"
  trim_name_col[trim_name_col=="MATTHEWDAYES"] <- "MATTDAYES"
  trim_name_col[trim_name_col=="MATTHEWMCCRANE"] <- "MATTMCCRANE"
  trim_name_col[trim_name_col=="MATTSLATER"] <- "MATTHEWSLATER"
  trim_name_col[trim_name_col=="ROOSEVELTNIX"] <- "ROOSEVELTNIXJONES"
  trim_name_col[trim_name_col=="STEVENHAUSCHKA"] <- "STEPHENHAUSCHKA"
  trim_name_col[trim_name_col=="PATMAHOMES"] <- "PATRICKMAHOMES"
  trim_name_col[trim_name_col=="CHICAGODEFENSE"] <- "CHICAGOBEARS"
  trim_name_col[trim_name_col=="LARAMSDEFENSE"] <- "LOSANGELESRAMS"
  trim_name_col[trim_name_col=="JACKSONVILLEDEFENSE"]  <- "JACKSONVILLE"
  trim_name_col[trim_name_col=="BALTIMOREDEFENSE"] <- "JACKSONVILLEJAGUARS"
  trim_name_col[trim_name_col=="MINNESOTADEFENSE"] <- "MINNESOTAVIKINGS"
  trim_name_col[trim_name_col=="CLEVELANDDEFENSE"] <- "CLEVELANDBROWNS"
  trim_name_col[trim_name_col=="LACHARGERSDEFENSE"] <- "LOSANGELESCHARGERS"
  trim_name_col[trim_name_col=="HOUSTONDEFENSE"] <- "HOUSTONTEXANS"
  trim_name_col[trim_name_col=="DALLASDEFENSE"] <- "DALLASCOWBOYS"
  trim_name_col[trim_name_col=="DENVERDEFENSE"] <- "DENVERBRONCOS"
  trim_name_col[trim_name_col=="PHILADELPHIADEFENSE"] <- "PHILADELPHIAEAGLES"
  trim_name_col[trim_name_col=="NEWENGLANDDEFENSE"] <- "NEWENGLANDPATRIOTS"
  trim_name_col[trim_name_col=="NEWORLEANSDEFENSE"] <- "NEWORLEANSSAINTS"
  trim_name_col[trim_name_col=="BUFFALODEFENSE"] <- "BUFFALOBILLS"
  trim_name_col[trim_name_col=="PITTSBURGHDEFENSE"] <- "PITTSBURGHSTEELERS"
  trim_name_col[trim_name_col=="GREENBAYDEFENSE"] <- "GREENBAYPACKERS"
  trim_name_col[trim_name_col=="WASHINGTONDEFENSE"] <- "WASHINGTONREDSKINS"
  trim_name_col[trim_name_col=="TENNESSEEDEFENSE"]  <- "TENNESSEETITANS"
  trim_name_col[trim_name_col=="INDIANAPOLISDEFENSE"] <- "INDIANAPOLISCOLTS"
  trim_name_col[trim_name_col=="SEATTLEDEFENSE"] <- "SEATTLESEAHAWKS"
  trim_name_col[trim_name_col=="SANFRANCISCODEFENSE"] <- "SANFRANCISCO49ERS"
  trim_name_col[trim_name_col=="ARIZONADEFENSE"] <- "ARIZONACARDINALS"
  trim_name_col[trim_name_col=="NEWYORKDEFENSE"] <- "NEWYORKJETS"
  trim_name_col[trim_name_col=="ATLANTADEFENSE"] <- "ATLANTAFALCONS"
  trim_name_col[trim_name_col=="DETROITDEFENSE"] <- "DETROITLIONS"
  trim_name_col[trim_name_col=="CAROLINADEFENSE"] <- "CAROLINAPANTHERS"
  trim_name_col[trim_name_col=="MIAMIDEFENSE"] <- "MIAMIDOLPHINS"
  trim_name_col[trim_name_col=="TAMPABAYDEFENSE"] <- "TAMPABAYBUCCANEERS"
  trim_name_col[trim_name_col=="OAKLANDDEFENSE"] <- "OAKLANDRAIDERS"
  trim_name_col[trim_name_col=="CINCINNATIDEFENSE"] <- "CINCINNATIBENGALS"  
  
  trim_name_col[trim_name_col=="BEARS"] <- "CHICAGOBEARS"
  trim_name_col[trim_name_col=="RAMS"] <- "LOSANGELESRAMS"
  trim_name_col[trim_name_col=="JAGUARS"]  <- "JACKSONVILLEJAGUARS"
  trim_name_col[trim_name_col=="RAVENS"] <- "BALTIMORERAVENS"
  trim_name_col[trim_name_col=="VIKINGS"] <- "MINNESOTAVIKINGS"
  trim_name_col[trim_name_col=="BROWNS"] <- "CLEVELANDBROWNS"
  trim_name_col[trim_name_col=="CHARGERS"] <- "LOSANGELESCHARGERS"
  trim_name_col[trim_name_col=="TEXANS"] <- "HOUSTONTEXANS"
  trim_name_col[trim_name_col=="COWBOYS"] <- "DALLASCOWBOYS"
  trim_name_col[trim_name_col=="BRONCOS"] <- "DENVERBRONCOS"
  trim_name_col[trim_name_col=="EAGLES"] <- "PHILADELPHIAEAGLES"
  trim_name_col[trim_name_col=="PATRIOTS"] <- "NEWENGLANDPATRIOTS"
  trim_name_col[trim_name_col=="SAINTS"] <- "NEWORLEANSSAINTS"
  trim_name_col[trim_name_col=="BILLS"] <- "BUFFALOBILLS"
  trim_name_col[trim_name_col=="STEELERS"] <- "PITTSBURGHSTEELERS"
  trim_name_col[trim_name_col=="PACKERS"] <- "GREENBAYPACKERS"
  trim_name_col[trim_name_col=="REDSKINS"] <- "WASHINGTONREDSKINS"
  trim_name_col[trim_name_col=="TITANS"]  <- "TENNESSEETITANS"
  trim_name_col[trim_name_col=="COLTS"] <- "INDIANAPOLISCOLTS"
  trim_name_col[trim_name_col=="SEAHAWKS"] <- "SEATTLESEAHAWKS"
  trim_name_col[trim_name_col=="49ERS"] <- "SANFRANCISCO49ERS"
  trim_name_col[trim_name_col=="CARDINALS"] <- "ARIZONACARDINALS"
  trim_name_col[trim_name_col=="JETS"] <- "NEWYORKJETS"
  trim_name_col[trim_name_col=="FALCONS"] <- "ATLANTAFALCONS"
  trim_name_col[trim_name_col=="LIONS"] <- "DETROITLIONS"
  trim_name_col[trim_name_col=="PANTHERS"] <- "CAROLINAPANTHERS"
  trim_name_col[trim_name_col=="DOLPHINS"] <- "MIAMIDOLPHINS"
  trim_name_col[trim_name_col=="BUCCANEERS"] <- "TAMPABAYBUCCANEERS"
  trim_name_col[trim_name_col=="RAIDERS"] <- "OAKLANDRAIDERS"
  trim_name_col[trim_name_col=="BENGALS"] <- "CINCINNATIBENGALS"  
  return(trim_name_col)
}

create_trim_name_col <- function(column_name) {
  column_name <- gsub("'","",column_name)
  column_name <- gsub("\\.","",column_name)
  column_name <- gsub("-","",column_name)
  column_name <- gsub(" IV","",column_name)
  column_name <- gsub(" III","",column_name)
  column_name <- gsub(" II","",column_name)
  column_name <- gsub(" Jr","",column_name)
  column_name <- gsub(" Sr","",column_name)
  column_name <- gsub(" ","",column_name)
  column_name <- toupper(column_name)
  return(column_name)
}

group_mode <- function(x) {
  ux <- unique(x)
  ux[which.max(tabulate(match(x, ux)))]
}

scale_column <- function(x){
  (x - mean(x, na.rm=TRUE)) / sd(x, na.rm=TRUE)
}

make_model_mutations <- function(pbp) {
  
  pbp <- pbp %>%
    dplyr::mutate(
      #for EP, CP, and WP model, xgb needs 0/1 for eras
      era0 = dplyr::if_else(.data$season <= 2001, 1, 0),
      era1 = dplyr::if_else(.data$season > 2001 & .data$season <= 2005, 1, 0),
      era2 = dplyr::if_else(.data$season > 2005 & .data$season <= 2013, 1, 0),
      era3 = dplyr::if_else(.data$season > 2013 & .data$season <= 2017, 1, 0),
      era4 = dplyr::if_else(.data$season > 2017, 1, 0),
      #for fg model, an era factor
      era = dplyr::case_when(
        .data$era0 == 1 ~ 0,
        .data$era1 == 1 ~ 1,
        .data$era2 == 1 ~ 2,
        .data$era3 == 1 | era4 == 1 ~ 3
      ),
      era = as.factor(.data$era),
      down1 = dplyr::if_else(.data$down == 1, 1, 0),
      down2 = dplyr::if_else(.data$down == 2, 1, 0),
      down3 = dplyr::if_else(.data$down == 3, 1, 0),
      down4 = dplyr::if_else(.data$down == 4, 1, 0),
      home = dplyr::if_else(.data$posteam == .data$home_team, 1, 0),
      model_roof = dplyr::if_else(is.na(.data$roof) | .data$roof == 'open' | .data$roof == 'closed', as.character('retractable'), as.character(.data$roof)),
      model_roof = as.factor(.data$model_roof),
      retractable = dplyr::if_else(.data$model_roof == 'retractable', 1, 0),
      dome = dplyr::if_else(.data$model_roof == 'dome', 1, 0),
      outdoors = dplyr::if_else(.data$model_roof == 'outdoors', 1, 0)
    )
  
  return(pbp)
}
