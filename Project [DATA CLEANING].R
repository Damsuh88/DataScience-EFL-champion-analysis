#1 Import libraries (tidyverse = data manipulation, lubridate = managing time/dates)
library(tidyverse) 
library(lubridate)

#2 Load dataset
raw_data <- read.csv("/Users/aishah/Desktop/JAN26/Data Science/practice/England 2 CSV.csv")
print(raw_data)

#3 Clean dataset
cleaned_data <- raw_data %>%
  
  #3.1 Convert date string to actual date objects (format : day/month/year)
  mutate(Date = dmy(Date)) %>%
  
  #3.2 Remove 'Display_Order' & League (Redundant Columns)
  select(-Display_Order, -League)

View(cleaned_data)

#Check to see missing (NA values) for each column
summary(cleaned_data)

#Handle Missing Values
# Find the row with missing values
problem_row <- cleaned_data %>% 
  filter(!complete.cases(.))

print(problem_row)

#Remove that NA row
final_cleaned_data <- cleaned_data %>% 
  drop_na() %>%
  
  #Add new columns (Points & Goal Difference)
  mutate(
    H_points = case_when(
      `FT.Result` == "H" ~ 3, 
      `FT.Result` == "D" ~ 1, 
      TRUE ~ 0
    ),
    A_points = case_when(
      `FT.Result` == "A" ~ 3, 
      `FT.Result` == "D" ~ 1, 
      TRUE ~ 0
    ),
    Goal_Diff = `FTH.Goals` - `FTA.Goals`
  )

#Check again missing values
sum(is.na(final_cleaned_data))

#See new columns
View(final_cleaned_data)

#Export to local computer
write_csv(final_cleaned_data, "~/Desktop/JAN26/Data Science/practice/final_cleaned_data.csv")