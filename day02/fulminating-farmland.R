library(tidyverse)

program   = tibble(colour = unlist(str_split(read_lines("day02/input"), "")))
waypoints = tibble(colour = unlist(str_split("roygbv", ""))) |> 
  rowid_to_column("value")

# Parts I and II
program |> 
  left_join(waypoints) |> 
  # mutate(value = replace_when(value, colour == "r" ~ 7)) |> # Part II
  # arrange(-value) |> 
  mutate(distance = value - lag(value, default = 1)) |> 
  mutate(distance = case_when(distance == 0 ~ 6,
                              distance < 0  ~ distance + 6,
                              TRUE ~ distance)) |> 
  summarise(sum(distance))
