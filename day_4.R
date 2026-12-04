library(combinat)
library(dplyr)
library(stringr)

input <- read.table("./inputs/day_4.txt", col.names="barcode")
input <- input$barcode

compare.sets <- function(string, window.length){
  string_vec <- str_split(string, "")[[1]]
  string_vec[string_vec == "?"] = NA

  length.of.string <- length(string_vec)
  if(length.of.string %% window.length != 0){
    elements.to.add <- ceiling(length.of.string / window.length)*window.length - length.of.string
    string_vec <- c(string_vec, rep(NA, elements.to.add))
  }

  decomposed <- matrix(string_vec, window.length)

  number.of.rows <- dim(decomposed)[2]
  trues <- list()
  combos.to.test <- combn(1:number.of.rows, 2)

  if(is.null(dim(combos.to.test))){
    comparison <- decomposed[,combos.to.test[1]] == decomposed[,combos.to.test[2]]
    if(all(comparison, na.rm=TRUE)){
      trues <- append(trues, TRUE)
    } else {return(FALSE)}
  } else {
    for(c in 1:dim(combos.to.test)[2]){
      i <- combos.to.test[,c][1]
      j <- combos.to.test[,c][2]
      # if(i == number.of.rows) {break}
      comparison <- decomposed[,i] == decomposed[,j]
      if(all(comparison, na.rm=TRUE)){
        trues <- append(trues, TRUE)
      } else {return(FALSE)}
    }
  }
  return(all(trues))
}


find.single.letters <- function(string){
  string_vec <- str_split(string, "")[[1]]
  set.of.letters <- unique(string_vec)
  without.int <- set.of.letters[set.of.letters != "?"]

  if(length(without.int) == 1){
    single.letter = TRUE
  } else if (length(without.int) == 0){
    single.letter = TRUE
  }
  else {
    single.letter = FALSE
  }
  return(single.letter)
}

test.combos <- function(input){
  instructions <- list()
  for (line in input){
    # print(line)
    if (find.single.letters(line)){
      instructions <- append(instructions, 1)
      next
    }
    length.of.line <- str_length(line)
    for(window in 2:length.of.line){
      if(window == length.of.line){
        instructions <- append(instructions, window)
      } else if (compare.sets(line, window)){
        instructions <- append(instructions, window)
        break
      }
    }
  }
  return(instructions)

}
instructions.list <- unlist(test.combos(input))
sum(instructions.list)

# part 2

input.without.new.lines <- function(vector_input){
  new.input <- ""
  for(line in vector_input)
  new.input <- paste0(new.input, line)
  return(new.input)
}
new_input <- input.without.new.lines(input)

(instruction.length <- test.combos(new_input))
