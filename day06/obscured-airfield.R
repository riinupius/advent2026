library(tidyverse)
library(igraph)
library(gghighlight)

input_orig = read_delim("day06/input", delim = "-",
                        col_names = c("from", "to"),
                        col_types = c(from = "i", to = "c"))

connections = input_orig |> 
  separate_longer_delim(to, delim = ",") |> 
  mutate(to = parse_number(to))

g = connections |> 
  graph_from_data_frame(directed = FALSE)

# Part I
g1 = g
while (vcount(g1) > 1){
  g1 = delete_vertices(g1, which(degree(g1) < 4))
}
degree(g1)

# Part II
known = tibble(id      = c("1",  "2",  "3"),
               true_x  = c(47,    29,  56),
               true_y  = c(30,    59,  35))
known |> 
  ggplot(aes(true_x, true_y, label = id)) +
  geom_label()

corners = which(degree(g) == 2)
distances(g, v = corners, to = corners)
coords = layout_on_grid(g, width = 41, height = 41) |> 
  as_tibble() |> 
  rename(x = V1, y = V2) |> 
  rowid_to_column("index")

gnames = tibble(
  index = seq_len(vcount(g)),
  id = V(g)$name
)

lights = full_join(gnames, coords)

lights |> 
  ggplot(aes(x, y, label = id)) +
  geom_point(size = 0.2)+
  # gghighlight(
  #   id %in% c("1", "2", "3", "2026"),
  #   use_direct_label = FALSE
  # ) + 
  geom_label(data = filter(lights, id %in% c("1", "2", "3", "2026")),
             aes(x = x, y = y, label = id)) +
  coord_fixed()



# solutions <- tidyr::crossing(
#   x = seq(0, 100),
#   y = seq(0, 100)
# ) |>
#   filter(
#     abs(x - 29) + abs(y - 59) == 21,
#     abs(x - 56) + abs(y - 35) == 32,
#     abs(x - 47) + abs(y - 30) == 28
#   )
# 
# solutions
# path1  = shortest_paths(g, from = "2026", to = "1")
# path2  = shortest_paths(g, from = "2026", to = "2")
# path3  = shortest_paths(g, from = "2026", to = "3")
# sub <- igraph::induced_subgraph(g,
#                                 vids = c(path1$vpath[[1]],
#                                          path2$vpath[[1]],
#                                          path3$vpath[[1]]))
# plot(sub)
# 
# known_to_2026 = distances(g, v = "2026", to = as.character(known$id))
# 
# d1    = distances(g, v = "2026", to = "1")
# path1 = shortest_paths(g, from = "2026", to = "1")
# 
# d2 = distances(g, v = "2026", to = "2")
# d3 = distances(g, v = "2026", to = "3")
# 
# abs(x - 29) + abs(y - 59) = 20
# abs(x - 56) + abs(y - 35) = 31
# abs(x - 47) + abs(y - 30) = 27

# corners = which(degree(g) == 2)
# c1_c2 = shortest_paths(g, from = "17", "1206")$vpath[1] |> unlist()
# 
# closest_to_known = distances(g, v = as.character(known$id), c1_c2)
# min(closest_to_known)
# known3_to_edge = shortest_paths(g, from = "3", "183")$vpath[1] |> unlist()
# 
# known = known |> 
#   add_row(id = 183, x = 56+4, y = 35)
# 
# corners_to_centre = distances(g, v = "499", to = corners)
# corners_to1       = distances(g, v = "1", to = corners)
# 
# corner_distances  = distances(g, v = corners, to = corners)
# target_distances  = distances(g, v = "2026", to = corners)
# 
# #    17  1339 
# #  1206   267
# 
# d1 = target_distances["2026", "1206"] # bottom-left
# d2 = target_distances["2026", "267"]  # bottom-right
# d3 = target_distances["2026", "17"]   # top-left
# d4 = target_distances["2026", "1339"] # top-right
# 
# c(d1, d2, d3, d4)
# L = corners_to_centre[1]
# 
# # d1: bottom-left, d2: bottom-right
# # d3: top-left,    d4: top-right
# x <- (d1 - d2 + L) / 2
# y <- (d4 - d3 + L) / 2
# 
# paste0(c(x, y), collapse = ",")

# 24,29,9 not right not # 24,29
# 15,11 not
# 11,15 can't try