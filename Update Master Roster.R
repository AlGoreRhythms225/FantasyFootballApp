## This script utilizes the DynastyProcess roster instead of maintaining an existing roster

# Pull positions to standardize Fantasy positions
positions <- read.csv("Data/positions.csv", stringsAsFactors = FALSE)

## Pull DynastyProcess IDs for current players
urlfile <- "https://raw.githubusercontent.com/DynastyProcess/data/master/files/db_playerids.csv"
dp_players <- read_csv(url(urlfile))
dp_players$trim_name <- create_trim_name_col(dp_players$merge_name)
dp_players$trim_name <- clean_trim_name(dp_players$trim_name, dp_players$position)
names(dp_players)[names(dp_players)=='name'] <- 'player_name'
dp_players$position[dp_players$position=='PN'] <- 'P'
dp_players$position[dp_players$position=='PK'] <- 'K'
# dp_players <- dp_players %>% 
#   select(gsis_id, trim_name, player_name, mfl_id, sportradar_id, fantasypros_id, 
#          pfr_id, cfbref_id, sleeper_id, espn_id, fleaflicker_id, 
#          draft_year, draft_round, draft_pick, birthdate, position)
dp_players <- merge(dp_players,
                    positions,
                    by = "position",
                    all.x = TRUE)

write.csv(dp_players, "Data/players.csv", row.names = FALSE)
write.csv(dp_players, "2023/players.csv", row.names = FALSE)
