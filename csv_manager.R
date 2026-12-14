library(tidyverse)

csvs <- list.files(path = "data", pattern = "*.csv", full.names = TRUE)
col_names <- c('pff_PLAYID', 'pff_GAMEID', 'pff_GAMESEASON', 'pff_KICKYARDS', 'pff_2MINUTE', 'pff_HASH', 'pff_KICKER', 'pff_KICKRESULT', 'pff_NEGATIVEPFFGRADE', 'pff_POSITIVEPFFGRADE', 'pff_SCOREDIFFERENTIAL')
data = list()

for (i in 1:length(csvs)) {
  data[[i]] <- read_csv(csvs[i], col_select = col_names)
}

data[[1]] <- data[[1]] |> mutate(rain = 1)
data[[2]] <- data[[2]] |> mutate(rain = 2)
data[[3]] <- data[[3]] |> mutate(rain = 3)
data[[4]] <- data[[4]] |> mutate(rain = 0)
data[[5]] <- data[[5]] |> mutate(wind = 2)
data[[6]] <- data[[6]] |> mutate(wind = 3)
data[[7]] <- data[[7]] |> mutate(wind = 4)
data[[8]] <- data[[8]] |> mutate(wind = 5)
data[[9]] <- data[[9]] |> mutate(wind = 1)
data[[10]] <- data[[10]] |> mutate(wind = 0)

rain_data <- bind_rows(data[1:4])
wind_data <- bind_rows(data[5:10])

full_data <- right_join(rain_data, wind_data, by = c('pff_PLAYID', 'pff_GAMEID', 'pff_GAMESEASON', 'pff_KICKYARDS', 'pff_2MINUTE', 'pff_HASH', 'pff_KICKER', 'pff_KICKRESULT', 'pff_NEGATIVEPFFGRADE', 'pff_POSITIVEPFFGRADE', 'pff_SCOREDIFFERENTIAL'))

full_data_coded <- full_data |>
  #remove duplicates with differing weather data
  distinct(pff_PLAYID, pff_GAMEID, .keep_all = TRUE) |>
  replace_na(list(rain = 0)) |>
  #remove kicks with distance less than 10 yards
  filter(pff_KICKYARDS >= 10) |>
  mutate(
    kick_distance = pff_KICKYARDS,
    clutch = case_when(
      (pff_2MINUTE %in% c(2, 4) & pff_SCOREDIFFERENTIAL <= abs(8)) ~ 1,
      .default = 0
    ),
    year = pff_GAMESEASON,
    #one hot encode hash
    hashR = ifelse(pff_HASH == "R", 1, 0),
    hashC = ifelse(pff_HASH == "C", 1, 0),
    kicker =  pff_KICKER,
    kick_result = case_when(
      str_starts(pff_KICKRESULT, "MADE") ~ 1,
      .default = 0
    ),
    play_grade = case_when(
      str_equal(pff_KICKER, pff_NEGATIVEPFFGRADE) ~ -1,
      str_equal(pff_KICKER, pff_POSITIVEPFFGRADE) ~ 1,
      .default = 0
    )
  ) |>
  group_by(year, kicker) |>
  #dont want current play grade to be included in cumulative sum, so subtract it out
  mutate(pff_grade = cumsum(play_grade) - play_grade) |>
  ungroup() |>
  select(kick_distance, clutch, year, hashC, hashR, kicker, kick_result, pff_grade, rain, wind)

write_csv(full_data_coded, "created_csvs/cleaned_fg_data.csv")