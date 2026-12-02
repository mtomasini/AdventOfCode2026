"
We encountered a train that moves to cyclical colors red, orange, yellow, green, blue and violet.

The program of movement is a sequence of colors, starting at red; if the sequence has for example ro, it means
that the train will move 1 space, while if it says ry, it will move two, etc. Distances are always calculated
to the next time that color is encountered: if the program is roo, it will move from red to o (1 space), and then
to the next o (6 spaces) with a total of 7 spaces moved.

Sequence of colors: roygbv
"

library(stringr)

# data input
train_program <- read.table("./inputs/day_2.txt", col.names="sequence", header=FALSE)
train_program <- train_program[1,]

prog_length <- str_length(train_program)

# vectorize the strings
vec_program <- str_split(train_program, "")[[1]]

## part 1
space_between_stops <- function(letter_1, letter_2){
  "
  Function that calculates how much space there is between two sequential letters.
  It uses the cyclicity of the problem by inserting the modulo 6 (for 6 colors).
  "
  sequence <- c("r", "o", "y", "g", "b", "v")

  id_1 <- which(sequence == letter_1)
  id_2 <- which(sequence == letter_2)

  steps <- (id_2 - id_1) %% 6
  if (steps == 0) {steps = 6}

  return(steps)
}


"
here we calculate the tally of movements, the first being a movement between "r" and the first
letter of the sequence.
"
tally <- space_between_stops("r", vec_program[1])
for (i in 1:(prog_length-1)){

  tally <- tally + space_between_stops(vec_program[i], vec_program[i+1])
}
tally

## part 2
# note that there is no b in the program! (it does not matter)

"
Now we have to re-order the sequence so that the distance between subsequent letters is maximized.
The trick is to realize that this is a simple ordering where the program does all the same colors
(r, 6 spaces) and follow to the next color, which is v (5 spaces). But from v it will then do
all the v (6 spaces each) and pass to the next in reversed order (b). And so on.

So the system will do all the r, once they are finished it will go for the v, once finished they
should go for b (none), then g, then y, then o.
"
sequence <- c("r", "o", "y", "g", "b", "v")
sequence_by_distances <- c("r", "v", "b", "g", "y", "o")

# let's order the sequence according to the levels defined above:
ordered_sequence <- vec_program[order(factor(vec_program, levels=sequence_by_distances))]

# we redo the same tally as before, but starting at 6 (from "r" to "r").
tally <- 6
for (i in 1:(prog_length-1)){
  tally <- tally + space_between_stops(ordered_sequence[i], ordered_sequence[i+1])
}
tally
