library(tidyverse)
library(boot)
library(patchwork)
library(ggplot2)
library(dplyr)

df <- read_delim(here::here("hw2","data", "road_deaths.csv"), delim = ",", show_col_types = FALSE)
head(df)

sum(is.na(df))

mean(df$population)
mean(df$killed)
max(df$killed)

df <- df |> mutate(
  kill_rate = (100000/population) * killed
)

head(df)

max(df$kill_rate)

which(df$kill_rate == max(df$kill_rate))

print(df[747,])   # To je Tolmin leta 2019, litija ima najvecji kill rate za leto 2024
# Lahko sklepamo, da se trend iz leta v leto spreminja - bomo pa preverili

df_2024 <- df |> filter(year == 2024)
max(df_2024$kill_rate)
which(df_2024$kill_rate == max(df_2024$kill_rate))
print(df_2024[22, ])
