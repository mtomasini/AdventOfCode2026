library(dplyr)
library(igraph)
library(stringr)

input <- read.table("./inputs/day_6.txt")
input <- input$V1

input_test <- read.table("./inputs/day_6_test.txt")
input_test <- input_test$V1

# part 1
find.network.size <- function(connections){
  list.of.lights <- c()

  for(line in connections){
    # splitting by dash will always produce two elements; a number, and either a second number
    # or a sequence of comma separated numbers
    split.by.dash <- str_split(line, "-")[[1]]

    # the first number is the light to which all the other lights in this line are connected
    reference.light <- split.by.dash[1]
    if (reference.light %in% list.of.lights == FALSE){
      list.of.lights <- c(list.of.lights, as.numeric(reference.light))
    }

    if(str_length(split.by.dash[2]) > 1){
      connected.lights <- str_split(split.by.dash[2], ",")[[1]]
    } else if(str_length(split.by.dash[2])==1){
      connected.lights <- split.by.dash[2]
    }

    for(light in connected.lights){
      if (light %in% list.of.lights == FALSE){
        list.of.lights <- c(list.of.lights, as.numeric(light))
      }
    }
  }
  return(max(list.of.lights))
}

adjacency.matrix <- function(connections, network.size){
  adjacent <- matrix(0, nrow=network.size, ncol=network.size)

  for(line in connections){
    # splitting by dash will always produce two elements; a number, and either a second number
    # or a sequence of comma separated numbers
    split.by.dash <- str_split(line, "-")[[1]]

    # the first number is the light to which all the other lights in this line are connected
    reference.light <- split.by.dash[1]

    if(str_length(split.by.dash[2]) > 1){
      connected.lights <- str_split(split.by.dash[2], ",")[[1]]
    } else if(str_length(split.by.dash[2])==1){
      connected.lights <- split.by.dash[2]
    }

    for(light in connected.lights){
      reference.num <- as.numeric(reference.light)
      light.to.connect <- as.numeric(light)

      adjacent[reference.num, light.to.connect] = 1
      adjacent[light.to.connect, reference.num] = 1
    }
  }
  return(adjacent)
}

input.to.check <- input
size <- find.network.size(input.to.check)
matrix.input <- adjacency.matrix(input.to.check, size)
network <- graph_from_adjacency_matrix(matrix.input)
between <- betweenness(network, directed=FALSE)
which.max(between)


# part 2

shortest.1.2026 <- shortest_paths(network, from = 1, to = 2026)
shortest.2.2026 <- shortest_paths(network, from = 2, to = 2026)
shortest.3.2026 <- shortest_paths(network, from = 3, to = 2026)

length.path <- function(path){
  return(length(path$vpath[[1]]))
}

loc.1 <- c(47,30)
loc.2 <- c(29,59)
loc.3 <- c(56,35)

generate.couplets <- function(sum){
  couplets <- c()
  for(i in 1:(sum-1)){
    couplets <- cbind(couplets, c(i, sum-i))
  }
  return(couplets)
}

find.all.locations <- function(loc, distance){
  couplets <- generate.couplets(distance)
  possible.points <- c()
  for(i in 1:dim(couplets)[2]){
    possible.points <- cbind(possible.points, loc + couplets[,i])
    possible.points <- cbind(possible.points, loc - couplets[,i])
    possible.points <- cbind(possible.points, c(loc[1] + couplets[,i][1], loc[2] - couplets[,i][2]))
    possible.points <- cbind(possible.points, c(loc[1] - couplets[,i][1], loc[2] + couplets[,i][2]))
  }
  return(possible.points)
}

locations.1 <- find.all.locations(loc.1, length.path(shortest.1.2026)-1)
locations.2 <- find.all.locations(loc.2, length.path(shortest.2.2026)-1)
locations.3 <- find.all.locations(loc.3, length.path(shortest.3.2026)-1)

locations.in.common.2026 <- c()
for(i in 1:dim(locations.1)[2]){
  for(j in 1:dim(locations.2)[2]){
    if(identical(locations.1[,i], locations.2[,j])){

      for(y in 1:dim(locations.3)[2]){
        if(identical(locations.2[,j], locations.3[,y])){
          locations.in.common.2026 <- cbind(locations.in.common.2026, locations.3[,y])
          print(cbind(locations.1[,i], locations.2[,j], locations.3[,y]))
        }
      }
    }
  }
}
# problem: many points! (Due to using Manhattan distance)
# solution: find other triangulation points. Ideally, one with only one intersection
# with points 1,2 and 3

# by testing some numbers, I found the coordinates for ID 1000! So, let's use this to our advantage
shortest.1.1000 <- shortest_paths(network, from = 1, to = 1000)
shortest.2.1000 <- shortest_paths(network, from = 2, to = 1000)
shortest.3.1000 <- shortest_paths(network, from = 3, to = 1000)

locations.1 <- find.all.locations(loc.1, length.path(shortest.1.1000)-1)
locations.2 <- find.all.locations(loc.2, length.path(shortest.2.1000)-1)
locations.3 <- find.all.locations(loc.3, length.path(shortest.3.1000)-1)

locations.in.common.1000 <- c()
for(i in 1:dim(locations.1)[2]){
  for(j in 1:dim(locations.2)[2]){
    if(identical(locations.1[,i], locations.2[,j])){
      for(y in 1:dim(locations.3)[2]){
        if(identical(locations.2[,j], locations.3[,y])){
          locations.in.common.1000 <- cbind(locations.in.common.1000, locations.3[,y])
          print(cbind(locations.1[,i], locations.2[,j], locations.3[,y]))
        }
      }
    }
  }
}
locations.in.common.1000
# COORDINATES FOR ID = 1000 ARE 50, 66
loc.4 <- c(50, 66)

shortest.1.2026 <- shortest_paths(network, from = 1, to = 2026)
shortest.2.2026 <- shortest_paths(network, from = 2, to = 2026)
shortest.3.2026 <- shortest_paths(network, from = 3, to = 2026)
shortest.1000.2026 <- shortest_paths(network, from = 1000, to = 2026)

locations.1 <- find.all.locations(loc.1, length.path(shortest.1.2026)-1)
locations.2 <- find.all.locations(loc.2, length.path(shortest.2.2026)-1)
locations.3 <- find.all.locations(loc.3, length.path(shortest.3.2026)-1)
locations.4 <- find.all.locations(loc.4, length.path(shortest.1000.2026)-1)

locations.in.common <- c()
for(i in 1:dim(locations.1)[2]){
  for(j in 1:dim(locations.2)[2]){
    if(identical(locations.1[,i], locations.2[,j])){

      for(y in 1:dim(locations.3)[2]){
        if(identical(locations.2[,j], locations.3[,y])){
          for(z in 1:dim(locations.4)[2]){
            if(identical(locations.2[,j], locations.4[,z])){
              locations.in.common <- cbind(locations.in.common, locations.3[,y])
              print(cbind(locations.1[,i], locations.2[,j], locations.3[,y]))
            }
          }

        }
      }
    }
  }
}
locations.in.common


plot(locations.1[1,], locations.1[2,], xlim=c(0, 100), ylim=c(0, 100), xlab="x", ylab="y")
points(locations.2[1,], locations.2[2,], xlim=c(0, 100), ylim=c(0, 100))
points(locations.3[1,], locations.3[2,], xlim=c(0, 100), ylim=c(0, 100))
points(loc.1[1], loc.1[2], col="green")
points(loc.2[1], loc.2[2], col="blue")
points(loc.3[1], loc.3[2], col="orange")
points(loc.4[1], loc.4[2], col="purple")
points(locations.4[1,], locations.4[2,])
points(locations.in.common[1,], locations.in.common[2,], xlim=c(0, 100), ylim=c(0, 100), col="red",pch=19)
