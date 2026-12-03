"
Today we are handed a map with hashtags and dots. Hashtags represent trees. We need to find all occurrences on the
map where the trees form a square.
"
library(stringr)
tree_map <- read.table("./inputs/day_3.txt", header=FALSE, comment.char="")
tree_map <- tree_map$V1

test_map <- read.table("./inputs/day_3_test_1.txt", header=FALSE, comment.char="")
test_map <- test_map$V1

detect_square <- function(map){
  tally = 0
  for (line in 1:length(map)){
    # search trees line by line
    vectorized.line <- str_split(map[line], "")[[1]]
    tree.index <- which(vectorized.line == "#")
    number.of.trees <- length(tree.index)
    # for each tree, find the next tree on the line and verify if part of square
    if(number.of.trees > 0){
      for (i in 1:(number.of.trees-1)){
        index.1 <- tree.index[i]
        for (j in (i+1):number.of.trees){
          index.2 <- tree.index[j]
          # check how wide is the potential square
          distance.between.trees <- index.2 - index.1

          # find the equivalent line for completing the square, and stop the process if out of bound
          index.of.line.to.check <- line + distance.between.trees
          if(index.of.line.to.check > length(map)){
            next
          }

          # vectorize equivalent line and check for trees
          vectorized.line.to.check <- str_split(map[index.of.line.to.check], "")[[1]]
          if((vectorized.line.to.check[index.1] == "#") & (vectorized.line.to.check[index.2] == "#")){
            tally = tally + 1
          }
        }
      }
    }
  }
  return(tally)
}

detect_square(tree_map)

# part 2
"
Now we need to do the same but with rotations!
"

# define new test_map with 5 squares
test_map <- read.table("./inputs/day_3_test_2.txt", header=FALSE, comment.char="")
test_map <- test_map$V1

test_map <- test_map %>%
  sapply(function(x) str_split(x,"") %>% unlist) %>%
  unname %>% t

test.trees <- which(test_map == "#", arr.ind=TRUE)

tree_map <- tree_map %>%
  sapply(function(x) str_split(x,"") %>% unlist) %>%
  unname %>% t

find.corner.vector <- function(corner.1, corner.2){
  vector.to.vertex.2 <- corner.2 - corner.1
  if(vector.to.vertex.2[1] > 0){
    vector.to.vertex.3 <- c(vector.to.vertex.2[2], -vector.to.vertex.2[1])
    vertex.3 <- corner.1 + vector.to.vertex.3
    vertex.4 <- corner.2 + vector.to.vertex.3
  } else {
    vector.to.vertex.3 <- c(-vector.to.vertex.2[2], vector.to.vertex.2[1])
    vertex.3 <- corner.1 + vector.to.vertex.3
    vertex.4 <- corner.2 + vector.to.vertex.3
  }

  return(rbind(vertex.3, vertex.4))
}

detect_rotated_square <- function(map){
  tally = 0
  map.dim.x <- dim(map)[1]
  map.dim.y <- dim(map)[2]
  trees.at <- which(map == "#", arr.ind=TRUE)
  number.of.trees <- dim(trees.at)[1]
  for(i in 1:number.of.trees){
    corner.1 <- trees.at[i,]

    for(j in (i+1):number.of.trees){
      if(i == number.of.trees){ next }
      corner.2 <- trees.at[j,]

      corners <- find.corner.vector(corner.1, corner.2)

      corner.3 <- corners[1,]
      corner.4 <- corners[2,]

      if (corner.3[1] < 1 || corner.3[1] > map.dim.x){ next }
      if (corner.4[1] < 1 || corner.4[1] > map.dim.x){ next }
      if (corner.3[2] < 1 || corner.3[2] > map.dim.y){ next }
      if (corner.4[2] < 1 || corner.4[2] > map.dim.y){ next }

      if((map[corner.3[1], corner.3[2]] == "#") & (map[corner.4[1], corner.4[2]] == "#")){
        tally <- tally + 1
      }
    }
  }
  return(tally/2)
}
detect_rotated_square(tree_map)
