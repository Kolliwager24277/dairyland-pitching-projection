X2024_DCL_Pitch_by_Outing <- read_csv("Sports Modeling/2024_DCL_Pitch_by_Outing.csv")

Pitch_Data<-X2024_DCL_Pitch_by_Outing %>%
  mutate(Whole_Innings = floor(IP),
         Fractional_Innings = IP %% 1,
         Outs_Recorded = (Whole_Innings * 3) + (Fractional_Innings * 10)) %>%
  mutate(Game_ERA = (ER / Outs_Recorded) * 27) %>%
  mutate(Game_PC_per_Out = ifelse(Outs_Recorded > 0, PC / Outs_Recorded, NA))

games_scheduled <- data.frame(
  Team = c("Mapaches", "River Rats", "Cheese Kings", "Bobbers", "Foxes", "Beach Bums"),
  Total_Games_Scheduled = c(27, 28, 28, 28, 27, 28)
)

Team_GP <- Pitch_Data %>%
  group_by(Team) %>%
  summarise(Total_Games_Played = n_distinct(game_id), .groups = 'drop')

remaining_games <- games_scheduled %>%
  left_join(Team_GP, by = "Team") %>%
  mutate(Games_Remaining = Total_Games_Scheduled - Total_Games_Played)

Pitch_Data <- Pitch_Data %>%
  mutate(Appearance = 1)

Pitch_Data$`Game Date` <- gsub("[^0-9/]", "", Pitch_Data$`Game Date`)
Pitch_Data$`Game Time` <- gsub("[^0-9:]", "", Pitch_Data$`Game Time`)

Pitch_Data$DateTime <- as.POSIXct(paste(Pitch_Data$`Game Date`, Pitch_Data$`Game Time`),
                                  format = "%m/%d/%Y %H:%M")

Pitch_Data$DateTime <- as.Date(Pitch_Data$DateTime)

Pitch_Data$Week <- format(Pitch_Data$DateTime, "%Y-%W")

Team_Innings <- Pitch_Data %>%
  group_by(Team, game_id) %>%
  summarise(Team_Total_Outs = sum(Outs_Recorded, na.rm = TRUE),
            Team_Innings_Pitched = Team_Total_Outs / 3,
            .groups = 'drop')

Ave_Innings <- Team_Innings %>%
  summarise(Ave_Innings = mean(Team_Innings_Pitched))

Ave_Innings <- Ave_Innings$Ave_Innings

Season_Innings <- games_scheduled %>%
  mutate(Season_Innings = Ave_Innings * Total_Games_Scheduled,
         Season_Outs = 3 * Season_Innings)


Pitch_Data2 <- Pitch_Data %>%
  left_join(Team_Innings, by = c("Team", "game_id"))

Player_Total_Games <- Pitch_Data2 %>%
  group_by(Team, Player) %>%
  summarise(
    Total_Games_Pitched = n(),
    Total_GS = sum(GS))

Pitch_Data2 <- Player_Total_Games %>%
  left_join(Pitch_Data2, by = c("Team", "Player"))

Pitch_Data2 <- Pitch_Data2 %>%
  mutate(Pct_Game_Pitched = ifelse(Outs_Recorded > 0, (Outs_Recorded / Team_Total_Outs)*100, NA))

Pitch_Data2 <- Pitch_Data2 %>%
  mutate(
    Condition1 = PC > 60,
    Condition2 = Pct_Game_Pitched > 40,
    Condition_Automatic = PC > 70,
    Condition3 = (Total_GS/ Total_Games_Pitched) > 0.8 , 
    Condition_Count = as.integer(Condition1) + as.integer(Condition2) + as.integer(Condition3),
    Starter_Outing = as.numeric(Condition_Automatic | Condition_Count >= 2 )  # True if any condition is met
  )


Pitcher_Starter_Percentage <- Pitch_Data2 %>%
  group_by(Player) %>%
  summarise(
    Total_PlayerGames_Pitched = n(),
    Starter_Outings = sum(Starter_Outing, na.rm = TRUE),
    Percentage_Starter_Outings = (Starter_Outings / Total_PlayerGames_Pitched) * 100)


Enhanced_Pitch_Data <- Pitch_Data2 %>%
  left_join(Pitcher_Starter_Percentage, by = c("Player"))

Enhanced_Pitch_Data <- Enhanced_Pitch_Data %>%
  mutate(
    BadCondition1 = Game_PC_per_Out >= 9,  # More than 12 pitches per out
    BadCondition2 = Outs_Recorded < 9,  # Pitched less than 3 innings
    BadCondition3 = Starter_Outings >= 1,  # Has had a starter outing before
    BadCondition_Count = as.integer(BadCondition1) + as.integer(BadCondition2) + as.integer(BadCondition3),
    Bad_Starter_Outing = as.numeric(BadCondition_Count >= 3 & Starter_Outing == 0) # True if at least three bad conditions are met
  )

Player_Data <- Enhanced_Pitch_Data %>%
  group_by(Player) %>%
  summarise(
    PlayerTotal_Outs = sum(Outs_Recorded, na.rm = TRUE),
    Total_PC = sum(PC),
    Games_Started = sum(as.integer(GS), na.rm = TRUE),
    Avg_Percentage_Starter_Outings = max(Percentage_Starter_Outings, na.rm = TRUE),  # Assuming averaging if applicable
    Total_Starter_Outings = sum(Starter_Outing, na.rm = TRUE) + sum(Bad_Starter_Outing),  # Sum if these indicate per game/outings
    Total_Games = max(Total_PlayerGames_Pitched, na.rm = TRUE)  # Sum if this indicates per game appearance
  )

Player_Data <- Player_Data %>%
  mutate(
    Player_Avg_Outs_Per_Game = PlayerTotal_Outs / Total_Games,
    Player_Avg_Pitch_Count_Per_Game = Total_PC / Total_Games,
    Player_PC_per_Out = Total_PC / PlayerTotal_Outs
  )

Player_Data <- Player_Data %>%
  mutate(Percentage_Games_Started = (Total_Starter_Outings / Total_Games) * 100,
         Position = case_when( PlayerTotal_Outs <= 3 & Total_Games == 1 ~ "Position Player",  # Identify position players
                               Percentage_Games_Started > 50 ~ "SP",  # Starting Pitcher if started more than 50% of games
                               Percentage_Games_Started >= 25 & Percentage_Games_Started <= 50 ~ "Hybrid",  # Hybrid if started 25% to 50% of games
                               TRUE ~ "RP"))

PlayerPosition <- Player_Data %>%
  select(Position, Player, Total_Starter_Outings)

Pitch_Data2 <- Pitch_Data2 %>%
  left_join(PlayerPosition, by = c("Player"))

position_players <- Player_Data %>%
  filter(Position == "Position Player") %>%
  pull(Player)

# Filter out position players from Pitch_Data2
Pitch_Data2 <- Pitch_Data2 %>%
  filter(!Player %in% position_players)

game_averages <- Pitch_Data2 %>%
  group_by(Team, game_id, Position) %>%
  summarise(
    Total_Appearances = sum(Appearance, na.rm = TRUE),  # Sum of appearances in each game
    Total_PC_Game = sum(PC, na.rm = TRUE), # Sum of pitch counts in each game
    Total_Outs_Game = sum(Outs_Recorded, na.rm = TRUE),  # Sum of outs recorded in each game
    .groups = 'drop'
  ) %>%
  mutate(
    Avg_PC_per_Appearance = ifelse(Total_Appearances == 0, NA, Total_PC_Game / Total_Appearances),
    Avg_Outs_per_Appearance = ifelse(Total_Appearances == 0, NA, Total_Outs_Game / Total_Appearances)
  )

season_averages <- game_averages %>%
  group_by(Position) %>%
  summarise(
    Season_Avg_Appearances = mean(Total_Appearances, na.rm = TRUE),  # Average number of total appearances per game per position
    Season_Avg_PC_per_Appearance = mean(Avg_PC_per_Appearance, na.rm = TRUE),
    Season_Avg_Outs_per_Appearance = mean(Avg_Outs_per_Appearance, na.rm = TRUE),
    .groups = 'drop'
  )

squared_differences <- game_averages %>%
  left_join(season_averages, by = "Position") %>%
  mutate(
    Sq_Diff_Appearances = (Total_Appearances - Season_Avg_Appearances)^2,
    Sq_Diff_PC_per_Appearance = (Avg_PC_per_Appearance - Season_Avg_PC_per_Appearance)^2,
    Sq_Diff_Outs_per_Appearance = (Avg_Outs_per_Appearance - Season_Avg_Outs_per_Appearance)^2
  ) %>%
  select(Team, game_id, Position, Sq_Diff_Appearances, Sq_Diff_PC_per_Appearance, Sq_Diff_Outs_per_Appearance)

variance_stats <- squared_differences %>%
  group_by(Position) %>%
  summarise(
    Total_Sq_Diff_Appearances = sum(Sq_Diff_Appearances, na.rm = TRUE),
    Total_Sq_Diff_PC_per_Appearance = sum(Sq_Diff_PC_per_Appearance, na.rm = TRUE),
    Total_Sq_Diff_Outs_per_Appearance = sum(Sq_Diff_Outs_per_Appearance, na.rm = TRUE),
    Count = n(),  # Count the number of observations per position
    Variance_Appearances = Total_Sq_Diff_Appearances / (Count - 1),
    Variance_PC_per_Appearance = Total_Sq_Diff_PC_per_Appearance / (Count - 1),
    Variance_Outs_per_Appearance = Total_Sq_Diff_Outs_per_Appearance / (Count - 1),
    .groups = 'drop'
  )

std_dev_stats <- variance_stats %>%
  mutate(
    Std_Dev_Appearances = sqrt(Variance_Appearances),
    Std_Dev_PC_per_Appearance = sqrt(Variance_PC_per_Appearance),
    Std_Dev_Outs_per_Appearance = sqrt(Variance_Outs_per_Appearance)
  )

Position_Stat_combined <- season_averages %>%
  left_join(std_dev_stats, by = "Position")




current_workload <- Pitch_Data2 %>%
  group_by(Team, Position) %>%
  summarise(
    Total_Current_Appearances = sum(Appearance, na.rm = TRUE),
    Total_Current_PC = sum(PC, na.rm = TRUE),
    Total_Current_Outs = sum(Outs_Recorded, na.rm = TRUE),
    .groups = 'drop'
  )

AvgTeam_Workload <- Pitch_Data2 %>%
  group_by(Team, game_id, Position) %>%
  summarise(
    Total_Appearances = sum(Appearance, na.rm = TRUE),
    Total_PC = sum(PC, na.rm = TRUE),
    Total_Outs = sum(Outs_Recorded, na.rm = TRUE),
    .groups = 'drop'
  ) %>%
  group_by(Team, Position) %>%
  summarise(
    Avg_Appearances_Per_Game = mean(Total_Appearances, na.rm = TRUE),
    Avg_PC_Per_Game = mean(Total_PC, na.rm = TRUE),
    Avg_Outs_Per_Game = mean(Total_Outs, na.rm = TRUE),
    .groups = 'drop'
  )

Team_Workload_SD <- Pitch_Data2 %>%
  group_by(Team, game_id, Position) %>%
  summarise(
    Total_Appearances = sum(Appearance, na.rm = TRUE),
    Total_PC = sum(PC, na.rm = TRUE),
    Total_Outs = sum(Outs_Recorded, na.rm = TRUE),
    .groups = 'drop'
  ) %>%
  group_by(Team, Position) %>%
  summarise(
    SD_Appearances_Per_Game = sd(Total_Appearances, na.rm = TRUE),
    SD_PC_Per_Game = sd(Total_PC, na.rm = TRUE),
    SD_Outs_Per_Game = sd(Total_Outs, na.rm = TRUE),
    .groups = 'drop'
  )

Projected_Workload <- remaining_games %>%
  left_join(AvgTeam_Workload, by = "Team") %>%
  mutate(
    Projected_Remaining_Appearances = Avg_Appearances_Per_Game * Games_Remaining,
    Projected_Remaining_PC = Avg_PC_Per_Game * Games_Remaining,
    Projected_Remaining_Outs = Avg_Outs_Per_Game * Games_Remaining
  ) %>%
  select(Team, Position, Games_Remaining, Projected_Remaining_Appearances, Projected_Remaining_PC, Projected_Remaining_Outs)

Total_Season_Workload <- current_workload %>%
  left_join(Projected_Workload, by = c("Team", "Position")) %>%
  mutate(
    Total_Season_Appearances = Total_Current_Appearances + Projected_Remaining_Appearances,
    Total_Season_PC = Total_Current_PC + Projected_Remaining_PC,
    Total_Season_Outs = Total_Current_Outs + Projected_Remaining_Outs
  )

Team_Positions <- Pitch_Data2 %>%
  group_by(Team, Position) %>%
  summarise(
    Current_Pitchers = n_distinct(Player),
    .groups = 'drop'
  )

# Join the total_workload dataset with the total_positions_long dataset
Avg_Season_Workload <- Team_Positions %>%
  left_join(Total_Season_Workload, by = c("Team", "Position"))



Total_Appearances <- Total_Season_Workload %>%
  group_by(Position) %>%
  summarise(Total_PosAppearances = sum(Total_Season_Appearances, na.rm = TRUE))

# Calculate the average outs per appearance for each position
avg_outs_per_appearance <- Position_Stat_combined %>%
  select(Position, Season_Avg_Outs_per_Appearance, Std_Dev_Outs_per_Appearance)

# Join total appearances with average outs per appearance
Total_Outs <- Total_Appearances %>%
  left_join(avg_outs_per_appearance, by = "Position") %>%
  mutate(Total_Outs = Total_PosAppearances * Season_Avg_Outs_per_Appearance)

# Calculate the total number of players per position
Total_Players <- Team_Positions %>%
  group_by(Position) %>%
  summarise(Total_Players = sum(Current_Pitchers, na.rm = TRUE))

# Join total outs with total players
Combined_PosData <- Total_Outs %>%
  left_join(Total_Players, Total_Appearances, by = "Position")

# Calculate the average outs per player and standard deviation
Szn_AvgWorkload <- Combined_PosData %>%
  mutate(
    Avg_Outs_Per_Player = Total_Outs / Total_Players,
    Appearances_per_Out = Total_PosAppearances / Total_Players,
    Szn_SD_Outs_per_Appearance = sqrt((Std_Dev_Outs_per_Appearance^2) * Appearances_per_Out))


PosSeason_Out_Distribution <- Pitch_Data2 %>%
  group_by(Position) %>%
  summarise(PosOuts = sum(Outs_Recorded)) 

Season_Outs <- Pitch_Data2 %>%
  summarise(Total_Season_Outs = sum(Outs_Recorded)) %>%
  summarise(Totaltot_Season_Outs = sum(Total_Season_Outs)) %>%
  pull(Totaltot_Season_Outs)

# Step 2: Calculate Position Outs Percentage
PosSeason_Out_Distribution <- PosSeason_Out_Distribution %>%
  mutate(Pos_Out_Percentage = PosOuts / Season_Outs)


Outs_Distribution <- data.frame(
  Position = c("SP", "RP", "Hybrid"),
  Proportion = c(0.40, 0.40, 0.20)
)

# Calculate the outs each position needs to handle
Outs_by_Position <- Season_Innings %>%
  tidyr::crossing(Outs_Distribution) %>%
  mutate(Position_Outs = Season_Outs * Proportion)


Outs_by_Position <- Outs_by_Position %>%
  left_join(Szn_AvgWorkload, by = "Position")


Players_Needed_CI <- Outs_by_Position %>%
  mutate(
    Standard_Error = Szn_SD_Outs_per_Appearance / sqrt(Season_Outs / Avg_Outs_Per_Player),
    Z_Score = 1.28,  # 80% confidence interval
    Marg_of_Error = Z_Score * Standard_Error,
    Players_Needed = Position_Outs / Avg_Outs_Per_Player,
    Lower_Bound = Players_Needed - Marg_of_Error,
    Upper_Bound = Players_Needed + Marg_of_Error
  ) %>%
  group_by(Position) %>%
  select(Position, Players_Needed, Marg_of_Error) %>%
  summarise(Positions_Needed = mean(Players_Needed))


write.csv(Pitch_Data2, "Pitch_Data2-RegularSeason.csv", row.names = FALSE)
write.csv(Players_Needed_CI, "Positions_Needed-RegularSeason.csv", row.names = FALSE)


DCL_Playoff_Pitching <- read_csv("DCL_Playoff_Pitching.csv")

DCL_Playoff_Pitching <- DCL_Playoff_Pitching %>%
  left_join(PlayerPosition, by = "Player")

Playoff_Pitcher_Stats <- DCL_Playoff_Pitching %>%
  group_by(Player, Team) %>%
  summarise(Total_H = sum(H),
            Total_R = sum(R),
            Total_ER = sum(ER),
            Total_BB = sum(BB),
            Total_SO = sum(SO),
            Total_PC = sum(PC),
            Total_Outs_Recorded = sum(`Outs Recorded`)) %>%
  left_join(PlayerPosition, by = "Player") %>%
  mutate(Position = ifelse(is.na(Position), "Position Player", Position))

Playoff_Position_Stats <- DCL_Playoff_Pitching %>%
  group_by(Position) %>%
  filter(`Outs Recorded` > 0) %>%
  summarise(Avg_PC = mean(PC),
            Avg_Outs = mean(`Outs Recorded`),
            SD_PC = sd(PC),
            SD_Outs = sd(`Outs Recorded`),
            Avg_PC_per_Out = mean(PC/`Outs Recorded`))

Kings_Bums_Filter <- Playoff_Pitcher_Stats %>%
  filter(Team %in% c("Cheese Kings", "Beach Bums"))

KB_Positions_Used <- Kings_Bums_Filter %>%
  group_by(Position, Team) %>%
  summarise(Players_Used = n_distinct(Player))

Kings_Bums_Positions <- Kings_Bums_Filter %>%
  group_by(Position) %>%
  summarise(Avg_Total_PC = mean(Total_PC))

Playoff_Positions_Needed <- Kings_Bums_Positions %>%
  left_join(Playoff_Position_Stats, by = "Position") %>%
  filter(Position %in% c("Hybrid", "SP", "RP"))

Playoff_Outs_Distribution <- data_frame(
  Position = c("Hybrid", "RP", "SP"),
  Proportion = c(0.20, 0.40, 0.50)
)
##I overstated the proportion to 110 percent instead of just 100 because about 10 percent of outs were recorded by position players this past year which is what the data is based on




Playoff_Positions_Needed <- Playoff_Positions_Needed %>%
  mutate(
    Required_Outs = Playoff_Outs_Distribution$Proportion * (5 * 27),  # Assuming 27 outs per game
    Required_PC = Required_Outs * Avg_PC_per_Out,
    Required_Players = Required_PC / Avg_Total_PC
  )

Avg_Playoff_Positions_Needed <- Playoff_Positions_Needed %>%
  select(Position, Required_Players, Required_PC, Avg_Total_PC)

write.csv(Avg_Playoff_Positions_Needed, "Playoff_Positions_Needed.csv", row.names = FALSE)
write.csv(KB_Positions_Used, "Playoff_Positions_Used_2024.csv", row.names = FALSE)
