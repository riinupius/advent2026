seed = "abcde"
start = 60
n = 8

i = 1
while (nchar(seed) < (start + n)){
  seed = paste0(seed,
                paste0(rev(strsplit(substr(seed, i, i+i-1), "")[[1]]), collapse = "")
  )
  i = i + 1
}
substr(seed, start, start+n-1)
