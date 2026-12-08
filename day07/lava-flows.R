library(tidyverse)
library(glue)
library(unglue)
library(igraph)

input_orig = tibble(orig = read_lines("day07/input-test"))

input = input_orig |> 
  mutate(unglue_data(orig, "{id} is {=.*}")) |> 
  mutate(unglue_data(orig, "{=.*} {x=[+-]?\\d+},{y=[+-]?\\d+}{=.*}", convert = TRUE)) |> 
  mutate(unglue_data(orig, "{=.*} from {from}")) |> 
  mutate(unglue_data(orig, "{=.*} between {p1} and {p2}")) |> 
  rowid_to_column("rule_id")

g = input |> 
  pivot_longer(one_of(c("from", "p1", "p2"))) |> 
  drop_na(value) |> 
  select(from = id, to = value, rule_id) |> 
  graph_from_data_frame()

#plot(g)
components(g)$no
# as warned, there's 2 groups, can disregard those nothing to do with SHOVEL
groups = components(g)$membership
g      = induced_subgraph(g, vids = which(groups == groups["SHOVEL"]))
plot(g)

dist = distances(g, v = "SHOVEL")
dist = tibble(
    id = colnames(dist),
    d = as.numeric(dist)) |> 
  arrange(d)

known = input |> 
  drop_na(x, y) |> 
  filter(is.na(from)) |> 
  select(id, x, y) |> 
  filter(id %in% dist$id)

for (myd in max(dist$d):1){
  print(myd)
  myd = 15
  solve = dist |> 
    filter(d == myd) |> 
    left_join(known)
  if ( all(!is.na(solve$x) ) ){
    next
  }
  solve |> 
    left_join(input, by = "id") |> 
    left_join(known, by = c("from" =  "id"))
}
