# Import libraries
library(tidyverse)
library(lubridate)
library(slider) #for rolling math

# Load the cleaned data
data <- read_csv("~/Desktop/JAN26/Data Science/practice/final_cleaned_data.csv")

View(data)

# Reshape Data (show matches by team and select important features)
team_results <- data %>%
  # Select Home Team columns
  select(Date, Season, Team = HomeTeam, Opponent = AwayTeam, Points = H_points, Goals = FTH.Goals, SOT = H.SOT, GA = FTA.Goals) %>%
  mutate(Is_Home = 1) %>%
  # Bind Away Team columns
  bind_rows(
    data %>% 
      select(Date, Season, Team = AwayTeam, Opponent = HomeTeam, Points = A_points, Goals = FTA.Goals, SOT = A.SOT, GA = FTH.Goals) %>%
      mutate(Is_Home = 0)
  ) %>%
  arrange(Team, Date)

View(team_results)

# Create Rolling Features
model_data <- team_results %>% 
  group_by(Season, Team) %>%
  mutate(
    #1 Points Before (team current points before the match)
    Points_Before = cumsum(lag(Points, default = 0)),
    #2 Recent Form (average points of team for past 5 games)
    Recent_Form = slide_dbl(lag(Points), mean, .before = 4, .complete = FALSE),
    #3 Attacking Momentum (average shots on target (SOT) for past 3 games)
    Attacking_Momentum = slide_dbl(lag(SOT), mean, .before = 2, .complete = FALSE),
    #4 Defensive Solidity (average goals against (GA) in past 5 games)
    Defensive_Solidity = slide_dbl(lag(GA), mean, .before = 4, .complete = FALSE)
    
  ) %>%
  ungroup()

#Handle NA at the start of season (input default values)
model_data <- model_data %>%
  replace_na(list(
    Recent_Form = 1.3, 
    Attacking_Momentum = 4.5, 
    Defensive_Solidity = 1.2
  ))

write_csv(model_data, "~/Desktop/JAN26/Data Science/practice/model_ready_data.csv")

View(head(model_data, 20))
