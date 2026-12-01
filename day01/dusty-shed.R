library(tidyverse)

containers = read_csv("day01/input", col_names = "container")

# Parts I and II
containers %>% 
  count(container, sort = TRUE) %>% 
  #slice_head(n = 3) %>% 
  slice_tail(n = 3) %>% 
  summarise(prod(container))
