library(dplyr)
library(stringr)

input <- read.table("./inputs/day_7.txt", sep="\n")
input <- input$V1

"
possible inputs:
- A is X,Y from B
- A is between C and D
- A is at X,Y
"

parse.input <- function(line){
  split.string <- str_split(line, " ")[[1]]

  if(split.string[3] == "between"){
    type <- "between"
    coordinate.x <- NA
    coordinate.y <- NA
    location.1 <- split.string[1]
    location.2 <- split.string[4]
    location.3 <- split.string[6]
  } else if(split.string[3] == "at"){
    type <- "location"
    coordinates <- str_split(split.string[4], ",")[[1]]
    coordinate.x <- as.numeric(coordinates[1])
    coordinate.y <- as.numeric(coordinates[2])
    location.1 <- split.string[1]
    location.2 <- NA
    location.3 <- NA
  } else {
    type <- "reference"
    coordinates <- str_split(split.string[3], ",")[[1]]
    coordinate.x <- as.numeric(coordinates[1])
    coordinate.y <- as.numeric(coordinates[2])
    location.1 <- split.string[1]
    location.2 <- split.string[5]
    location.3 <- NA
  }

  return(c(type, location.1, coordinate.x, coordinate.y, location.2, location.3))
}

parsed.matrix <- matrix(0,nrow=length(input), ncol=6)
for(i in 1:length(input)){
  parsed.matrix[i,] <- parse.input(input[i])
}
parsed <- data.frame(parsed.matrix)
colnames(parsed) <- c("type","loc.1", "x", "y", "loc.2", "loc.3")
parsed$x <- sapply(parsed$x, as.numeric)
parsed$y <- sapply(parsed$y, as.numeric)

parsed.locations <- parsed[parsed$type == "location",]
parsed.references <- parsed[parsed$type == "reference",]
parsed.betweens <- parsed[parsed$type == "between",]

# x is between -449, 12116
# y is between -381, 16745

known.locations <- parsed.locations[c("loc.1", "x", "y")]

both.refer.locat <- parsed.references$loc.1 %in% known.locations$loc.1
both.betwe.locat <- parsed.betweens$loc.1 %in% known.locations$loc.1

referenced.parsings <- parsed.references[both.refer.locat,]

find.locations.from.references <- function(reference, location){
  new.coordinates <- matrix(0, nrow=dim(reference)[1], ncol=3)
  i = 1
  for(i in 1:dim(reference)[1]){
    known.location <- location[location$loc.1 == reference[i,]$loc.1,][1,]

    new.coordinates[i,1] <- reference[i,]$loc.2
    new.coordinates[i,2] <- as.numeric(known.location$x) - as.numeric(reference[i,]$x)
    new.coordinates[i,3] <- as.numeric(known.location$y) - as.numeric(reference[i,]$y)
    i = i + 1
  }

  df <- data.frame(new.coordinates)
  colnames(df) <- c("loc.1", "x", "y")

  df$x <- sapply(df$x, as.numeric)
  df$y <- sapply(df$y, as.numeric)
  return(df)
}


find.reference.from.location <- function(reference, location){
  new.coordinates <- matrix(0, nrow=dim(reference)[1], ncol=3)
  i = 1
  for(i in 1:dim(reference)[1]){
    known.location <- location[location$loc.1 == reference[i,]$loc.2,][1,]

    new.coordinates[i,1] <- reference[i,]$loc.1
    new.coordinates[i,2] <- as.numeric(known.location$x) + as.numeric(reference[i,]$x)
    new.coordinates[i,3] <- as.numeric(known.location$y) + as.numeric(reference[i,]$y)
    i = i + 1
  }

  df <- data.frame(new.coordinates)
  colnames(df) <- c("loc.1", "x", "y")

  df$x <- sapply(df$x, as.numeric)
  df$y <- sapply(df$y, as.numeric)
  return(df)
}


find.location.from.between <- function(between, location){
  new.coordinates <- c()
  i = 1
  for(i in 1:dim(between)[1]){
    known.location.2 <- location[location$loc.1 == between[i,]$loc.2,][1,]
    known.location.3 <- location[location$loc.1 == between[i,]$loc.3,][1,]
    delta.x <- (as.numeric(known.location.3$x) - as.numeric(known.location.2$x))/2
    delta.y <- (as.numeric(known.location.3$y) - as.numeric(known.location.2$y))/2

    new.location <- between[i,]$loc.1
    new.coordinate.x <- as.numeric(known.location.2$x) + delta.x
    new.coordinate.y <- as.numeric(known.location.2$y) + delta.y
    new.coordinates <- rbind(new.coordinates, c(new.location, new.coordinate.x, new.coordinate.y))

    i = i + 1
  }

  df <- data.frame(new.coordinates)
  colnames(df) <- c("loc.1", "x", "y")

  df$x <- sapply(df$x, as.numeric)
  df$y <- sapply(df$y, as.numeric)
  return(df)
}


parsed.locations <- parsed[parsed$type == "location",]
parsed.references <- parsed[parsed$type == "reference",]
parsed.betweens <- parsed[parsed$type == "between",]
known.locations <- parsed.locations[c("loc.1", "x", "y")]
condition.1 = TRUE
condition.2 = TRUE
condition.3 = TRUE
condition.4 = TRUE
# find all cases where we locations are present
while(condition.4){

  while(condition.1){

    both.refer.locat <- parsed.references$loc.1 %in% known.locations$loc.1
    referenced.parsings <- parsed.references[both.refer.locat,]
    if(any(referenced.parsings$loc.1 == 'SHOVEL')){'HEY'}
    new.locations <- find.locations.from.references(referenced.parsings, known.locations)

    parsed.references <- parsed.references[!both.refer.locat,]

    known.locations <- rbind(known.locations, new.locations)
    condition.1 = any(parsed.references$loc.1 %in% known.locations$loc.1)

  }


  while(condition.2){
    both.betwe.locat <- (parsed.betweens$loc.2 %in% known.locations$loc.1 &
                           parsed.betweens$loc.3 %in% known.locations$loc.1)

    between.parsings <- parsed.betweens[both.betwe.locat,]
    new.locations <- find.location.from.between(between.parsings, known.locations)

    # eliminate parsed that we just did
    parsed.betweens <- parsed.betweens[!both.betwe.locat,]

    known.locations <- rbind(known.locations, new.locations)
    condition.2 = any((parsed.betweens$loc.2 %in% known.locations$loc.1 &
                       parsed.betweens$loc.3 %in% known.locations$loc.1))

  }


  while(condition.3){
    both.refer.locat <- parsed.references$loc.2 %in% known.locations$loc.1
    referenced.parsings <- parsed.references[both.refer.locat,]
    new.locations <- find.reference.from.location(referenced.parsings, known.locations)

    parsed.references <- parsed.references[!both.refer.locat,]

    known.locations <- rbind(known.locations, new.locations)
    condition.3 = any(parsed.references$loc.2 %in% known.locations$loc.1)
  }


  condition.1 = any(parsed.references$loc.1 %in% known.locations$loc.1)

  condition.2 = any((parsed.betweens$loc.2 %in% known.locations$loc.1 &
                       parsed.betweens$loc.3 %in% known.locations$loc.1))
  condition.3 = any(parsed.references$loc.2 %in% known.locations$loc.1)

  condition.4 = any(condition.1, condition.2, condition.3)

}


known.locations[known.locations$loc.1 == "SHOVEL",]

