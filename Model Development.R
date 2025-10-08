library(rio)
library(tidyverse)

teams <- import("2025 Teams.csv")
results <- import("CollegeFootballRankings24to20.csv") %>%
  filter(season != "2020") %>%
  rename(team_and_mascot = "Team", 
         code = "Team_id")
rankings <- import("WeekByWeekRankings2020to2025.csv") %>%
  filter(year != "2020") %>%
  rename(season = "year", 
          week = "Week")

#Start by merging the results to the team mappings 
data <- results %>%
  merge(teams, by = c("team_and_mascot", 
                      "code")) %>%
  select(-c(team_and_mascot)) %>%
  merge(rankings, by = c("Team", "week", "season"), all.x = TRUE) %>%
  select(-c("AP/CFP")) 

#Get the opponent's rank 
opponent_rank <- data %>%
  select(opponent = Team,
         opponent_rank = AP_rank,
         week, 
         season)

data <- data %>%
  merge(opponent_rank)

years <- c("2024", 
           "2023", 
           "2022", 
           "2021")
teams <- unique(data$Team)
lag_data <- matrix(nrow = 0, 
                   ncol = 4)
colnames(lag_data) <- c("Team", 
                        "week",
                        "season",
                        "rank_change")
for(i in 1:length(years)){
  for(j in 1:length(teams)){
  bin <- data %>% 
    filter(Team == teams[j] &
             season == years[i]) %>%
    arrange(as.numeric(week)) %>%
    mutate(AP_rank = ifelse(is.na(AP_rank), 26, AP_rank)) %>%
    mutate(rank_change = AP_rank - lag(AP_rank)) %>%
    filter(week != 1) %>%
    select(Team, 
           week, 
           season, 
           rank_change)
  lag_data <- rbind(lag_data, 
                    bin)
  }
}

data <- data %>%
  merge(lag_data)
write.csv(data, "mergedTrainingData.csv")
ranked_only <- data %>%
  filter(!is.na(AP_rank)) %>% 
  filter(win_loss != "Bye") %>%
  mutate(OT = as.numeric(OT), 
         win_loss = ifelse(win_loss == "W", 1, 0), 
         home_game = ifelse(home_game == "TRUE", 1, 0)) %>%
  mutate(OT_num = ifelse(OT == 0, 0, OT_num), 
         OT_num = ifelse(OT_num == " ", 1, OT_num), 
         OT_num = as.numeric(OT_num), 
         ranked_opponent = !is.na(opponent_rank))

model <- lm(rank_change ~ win_loss * ranked_opponent + 
            #  OT * OT_num +
             
              point_differential * ranked_opponent, 
            #  home_game * win_loss,# + 
             # CONF * win_loss, 
            data = ranked_only)
summary(model)

saveRDS(model, "CFB_reg.rds")