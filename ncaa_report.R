library(tidyverse)
library(httr)
library(janitor)
library(jsonlite)
library(purrr)
library(stringi)

# This code is designed to take Instat NCAA Division 1 data and
# combine it with data from the CHL drafts to see skater stats
# Goalies are included but no stats are shown.

# step 1 > go to instat and save skater data from NCAA Division 1
# save the file as a csv file with format of players_monthday_year
# example: "players_nov23_25.csv"

# bring in Mike's list he provided with players and their agents
agents <- read_csv('ncaa_list_with_agents_cleaned.csv') %>% 
  clean_names() %>% 
  mutate(dob = as.Date(birth_date)) %>% 
  separate(name, into = c("last", "first"), sep = ", ", remove = FALSE) %>%
  unite("player", first, last, sep = " ", remove = TRUE) %>% 
  select(player, dob, status:hometown)

# ingest instat NCAA Division 1 skater data
# save the excel file as a csv with naming structure shown in files
# join with draft data
instatDF <- read_csv('players_nov23_25.csv') %>% 
  clean_names() %>% 
  mutate(year = year(date_of_birth)) %>% 
  filter(year %in% c('2005', '2006', '2007', '2008', '2009')) %>% 
  select(player:shots_on_goal,year)

# combine Instat data with draft picks
combinedDF <- agents %>%
  left_join(instatDF, by = c("player")) %>%
  select(-team.y, -position, -year, -x_g_per_goal) %>% 
  rename(NCAA_team = 'team.x')

# bring in draft pick information that was saved earlier
draftPicks <- read_csv('draftPicks_since_2019.csv')

# build find report
final_report <- combinedDF %>% 
  left_join(draftPicks, by = c("player", "dob")) %>% 
  separate(time_on_ice, into = c("min", "sec"), sep = ":", fill = "right") %>%
  mutate(
    min = as.numeric(min),
    sec = as.numeric(sec),
    time_on_ice = round(min + sec/60, 2)
  ) %>%
  select(-min, -sec) %>%
  relocate(time_on_ice, .after = games_played) %>% 
  mutate(`toi/gp` = round(time_on_ice/games_played,2)) %>% 
  relocate(`toi/gp`, .after = games_played) %>%
  mutate(points = as.numeric(points)) %>% 
  mutate(`pts/gp` = round(points/games_played,2)) %>% 
  relocate(`pts/gp`, .after = points) %>% 
  arrange(desc(`pts/gp`), pos == "G")

# check and see if players appear
players_only_in_final_report <- final_report %>%
  anti_join(combinedDF, by = "player")

# see if there are duplicates
# seems to be duplicates due to qmjhl entry draft where players get drafted a second time
x <- final_report %>% 
  get_dupes(player)

write_csv(final_report, file = 'ncaa_data_nov23_25.csv')


# Code to get draft data only ---------------------------------------------


# code below gets stats draft information
# not needed for report on ncaa skaters
get_draft_picks <- function(years = c(2025, 2024, 2023, 2022, 2021, 2020, 2019)) {
  
  # Define all draft types
  draft_types <- c(
    'ohl-priority-selection',
    'ohl-u18-priority-selection',
    'qmjhl-entry-draft',
    'qmjhl-american-draft',
    'whl-prospects-draft',
    'whl-us-prospect-draft',
    'whl-expansion-draft'
  )
  
  # Initialize empty list to store results
  all_picks <- list()
  
  # Loop through each draft type
  for (draft in draft_types) {
    
    # Loop through each year
    for (year in years) {
      
      # Build URL
      str1 <- 'https://api.eliteprospects.com/v1/draft-types/'
      str2 <- '/selections?offset=0&limit=1000&sort=overall&year='
      str3 <- '&apiKey=0cMWKbnl12KJusOFQZjZK7BVLYLP343e'
      url <- paste0(str1, draft, str2, year, str3)
      
      # Try to pull data from API
      tryCatch({
        api_call <- GET(url)
        
        # Check if the request was successful
        if (api_call$status_code == 200) {
          # Convert hexadecimal content into character
          api_char <- base::rawToChar(api_call$content)
          
          # Pull json data
          api_json <- jsonlite::fromJSON(api_char, flatten = TRUE)
          
          # Check if data exists
          if (!is.null(api_json[["data"]]) && length(api_json[["data"]]) > 0) {
            # Process and store the data
            draft_picks <- as_tibble(api_json[["data"]]) %>% 
              clean_names() %>%
              mutate(
                dob = as.Date(player_date_of_birth),
                draftType = draft  # Add draft type identifier
              ) %>% 
              select(eliteID = 'player_id',
                     player = 'player_name', dob,
                     draftYear = 'year',
                     draftType,
                     round, overall,
                     draftTeam = 'team_name', 
                     draftLeague = 'team_league_name')
            
            all_picks[[paste(draft, year, sep = "_")]] <- draft_picks
            
            message(paste("Successfully retrieved data for", draft, "-", year))
          } else {
            message(paste("No data available for", draft, "-", year))
          }
        } else {
          message(paste("Failed to retrieve data for", draft, "-", year, "- Status code:", api_call$status_code))
        }
        
        # Add a small delay to be respectful to the API
        Sys.sleep(0.5)
        
      }, error = function(e) {
        warning(paste("Error retrieving data for", draft, "-", year, ":", e$message))
      })
    }
  }
  
  # Combine all drafts and years into a single tibble
  if (length(all_picks) > 0) {
    combined_picks <- bind_rows(all_picks)
    return(combined_picks)
  } else {
    warning("No data was successfully retrieved")
    return(tibble())
  }
}

# Use the function
draftPicks <- get_draft_picks()

write_csv(draftPicks, file = 'draftPicks_since_2019.csv')

# combine Instat data with draft picks
result <- draftPicks %>%
  left_join(instatDF, by = c("player", "dob")) %>% 
  rename(NCAA_team = 'team')

result2 <- instatDF %>%
  left_join(draftPicks, by = c("player", "dob")) %>% 
  rename(NCAA_team = 'team')

write_csv(result2, file = 'ncaa_instat.csv')
