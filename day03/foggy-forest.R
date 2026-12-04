filename = "day03/input"
len = nchar(readLines(filename, 1))

input_orig    = as.matrix(read.fwf(filename, widths = rep(1, len), comment.char = ""))
pad_right     = matrix(data = ".", nrow = 2*len, ncol = len)
pad_bottom    = matrix(data = ".", nrow = len,   ncol = len)
input         = cbind(rbind(input_orig, pad_bottom), pad_right)

trees = which(input == "#", arr.ind = TRUE)

# Part I
check_square = function(i, j){
  squares = 0
  for (n in 1:len){
    squares = squares + as.numeric(
      input[i, j+n] == "#" & # top-right
      input[i+n, j] == "#" & # bottom-left
      input[i+n, j+n] == "#") # bottom-right
  }
  return(squares)
}

total = 0
for (ii in 1:nrow(trees)){
  i = trees[ii, ][1]
  j = trees[ii, ][2]
  total = total + check_square(i, j)
}
total


# Part II
library(tidyverse)
straight = total
tree_tibble = trees |> as_tibble() |> mutate(id = paste(row, col, sep = "-"))


tree_pairs = crossing(tree_tibble |> rename(row1 = row, col1 = col, id1 = id),
                      tree_tibble |> rename(row2 = row, col2 = col, id2 = id)) |> 
  filter(col2 > col1, row2 > row1) |> 
  mutate(row3 =  (col2 - col1) + row2,
         col3 = -(row2 - row1) + col2,
         row4 =  (col2 - col1) + row1,
         col4 = -(row2  -row1) + col1) |> 
  mutate(id3 = paste(row3, col3, sep = "-"),
         id4 = paste(row4, col4, sep = "-")) |> 
  select(starts_with("id"))

rotated = tree_pairs |> 
  filter(id3 %in% tree_tibble$id) |> 
  filter(id4 %in% tree_tibble$id) |> 
  nrow()
  
straight + rotated



