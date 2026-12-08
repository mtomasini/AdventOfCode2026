library(stringi)
library(stringr)

raw.seed <- "vgbkdrqc"
pwd.start <- 1279
pwd.length <- 16

seed <- raw.seed
i = 1
while(str_length(seed) <= (pwd.start + pwd.length)){
  str.to.reverse <- str_sub(seed, start=i, end=(2*i-1))
  reversed <- stri_reverse(str.to.reverse)

  seed <- str_c(seed, reversed)
  i = i + 1
}

pwd <- str_sub(seed, start = pwd.start, end = pwd.start + pwd.length -1)
pwd
