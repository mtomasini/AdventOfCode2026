input <- read.table("./inputs/day_5.txt", sep=" ")
input_test <- read.table("./inputs/day_5_test.txt", sep=" ")

library(combinat)
library(gtools)
library(stringr)

# how many combinations of 9 buttons expressed 3 times?
nrow(permutations(9, 3, 1:9, repeats=TRUE))

# 729


read.button <- function(button){
  split.button <- str_split(button, "")[[1]]

  if(str_length(button) == 3){
    instruction <- "digit"
    number <- split.button[2]
    extra <- NA
  } else if(str_length(button) == 4){
    if(split.button[2] == "*"){
      instruction <- "multiply"
    } else if (split.button[2] == "/"){
      instruction <- "divide"
    }
    number <- split.button[3]
    extra <- NA
  } else if(str_length(button) == 5){
    instruction <- "octal"
    number <- NA
    extra <- NA
  } else if(str_length(button) == 6){
    if(split.button[2] == "b"){
      instruction <- "backspace"
      number <- NA
      extra <- NA
    } else {
      instruction <- "switch"
      number <- split.button[2]
      extra <- split.button[5]
    }
  }

  return(c(instruction, number, extra))
}

push.button <- function(display, button){
  what.button <- read.button(button)

  instruction <- what.button[1]
  number.1 <- what.button[2]
  number.2 <- what.button[3]

  if(instruction == "digit"){
    if(display == "0"){
      new.display <- number.1
    } else {
      new.display <- paste0(display, number.1)
    }
  } else if(instruction == "multiply"){
    new.display <- as.character(as.numeric(display)*as.numeric(number.1))
  } else if(instruction == "divide"){
    new.display <- as.character(floor(as.numeric(display)/as.numeric(number.1)))
  } else if(instruction == "octal"){
    new.display <- as.character(as.octmode(as.numeric(display)))
  } else if(instruction == "backspace"){
    if(str_length(display)==1){
      new.display <- "0"
    } else{
      new.display <- str_sub(display, 1, -2)
    }

  } else if(instruction == "switch"){
    new.display <- str_replace_all(display, number.1, number.2)
  }
  return(new.display)
}

find.combinations <- function(buttons.available, max.buttons){
  numbers.pushed <- c()

  for(n.of.buttons in 3:max.buttons){
    # calculate the permutations including n.of.buttons for the number of buttons available
    all.permutations <- permutations(ncol(buttons.available), n.of.buttons, 1:ncol(buttons.available), repeats=TRUE)

    for(i in 1:nrow(all.permutations)){
      # starting from a display of 0
      display.shown <- "0"
      buttons.to.push <- all.permutations[i,]
      for(j in buttons.to.push){
        display.shown <- push.button(display.shown, buttons.available[,j])
      }
      display.num <- as.numeric(display.shown)
      if(display.num %in% numbers.pushed == FALSE){
        numbers.pushed <- c(numbers.pushed, display.num)
      }
    }
  }
  return(numbers.pushed)
}

sum(find.combinations(input, 3))


# part 2
find.combinations.topped <- function(buttons.available, max.buttons){
  numbers.pushed <- c()

  for(n.of.buttons in 3:max.buttons){
    # calculate the permutations including n.of.buttons for the number of buttons available
    all.permutations <- permutations(ncol(buttons.available), n.of.buttons, 1:ncol(buttons.available), repeats=TRUE)

    for(i in 1:nrow(all.permutations)){
      # starting from a display of 0
      display.shown <- "0"
      buttons.to.push <- all.permutations[i,]
      for(j in buttons.to.push){
        new.display <- push.button(display.shown, buttons.available[,j])
        if(str_length(new.display) <= 4){
          display.shown <- new.display
        }
      }
      display.num <- as.numeric(display.shown)
      if(display.num %in% numbers.pushed == FALSE){
        numbers.pushed <- c(numbers.pushed, display.num)
      }
    }
  }
  return(numbers.pushed)
}
sum(find.combinations.topped(input_test, 6))
