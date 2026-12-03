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

