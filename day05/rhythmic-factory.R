library(tidyverse)
library(gtools)

buttons = read_lines("day05/input") |> 
  str_split(" ") |> 
  unlist()


button_presses3 = permutations(length(buttons), 3, buttons, repeats = TRUE) |> 
  as_tibble() |> 
  rename(x = V1, y = V2, z = V3)

button_presses2 = permutations(length(buttons), 2, buttons, repeats = TRUE) |> 
  as_tibble() |> 
  rename(x = V1, y = V2) |> 
  mutate(z = "no button")

button_presses1 = tibble(x = buttons, y = "no button", z = "no button")

button_presses = bind_rows(button_presses1, button_presses2) |> 
  bind_rows(button_presses3)

press_button = function(display, button){
  if (button == "no button"){
    return(display)
  } else if (button == "[oct]"){
    display <- sprintf("%o", display) |> 
      parse_number()
  } else if (button == "[bksp]"){
    if (nchar(as.character(display)) == 1){
      display = 0
    } else {
      display <- as.character(display) |> 
        str_remove(".$") |> 
        parse_number()
    }
  } else if (str_detect(button, fixed("*"))){
    n = parse_number(button)
    display = display*n
  } else if (str_detect(button, fixed("/"))){
    n = parse_number(button)
    display = floor(display/n)
  } else if (str_detect(button, fixed("->"))){
    nn = button |> str_remove_all("\\[|\\]") |> 
      str_split(fixed("->")) |> 
      unlist()
    display = display |> 
      as.character() |> 
      str_replace_all(nn[1], nn[2]) |> 
      parse_number()
  } else {
    n = str_remove_all(button, "\\[|\\]")
    display = paste0(as.character(display), n) |> 
      parse_number()
  }
  return(display)
}

# Part I

displays = button_presses |> 
  rowwise() |> 
  mutate(d1 = press_button(0,  x)) |> 
  mutate(d2 = press_button(d1, y)) |> 
  mutate(d3 = press_button(d2, z)) |> 
  ungroup()

displays |> 
  distinct(d3, .keep_all = TRUE) |> 
  arrange(d3) |> 
  summarise(sum(d3))
