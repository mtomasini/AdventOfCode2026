"
Our elves are at it again! We are about to embark in an adventure to deliver some gifts
on a train! Will the train be pulled by reindeers? We do not know yet.

The elven Kingdom must have had some real problems recently -- maybe a right wing
politician with a sledgehammer? -- because where once they had proper management systems,
now they only have disconnected databases and numbers.

We have a list of IDs determining the contents of crates necessary for the missions.
Unforunately, nobody knows what the IDs stand for anymore. Our Elves need to find the
ID corresponding to **contraptions**, **gizmos**, and **apparatuses**. We know that these
will be the three most common IDs in the list of crates. Let's get cracking!
"

library(dplyr)

input_1 <- read.table("./inputs/day_1.txt", )
colnames(input_1) <- "ID"

# we count by ID and sort the list:
counts <- input_1 |> count(ID, sort=TRUE)

# then we extract the first 3
most.common <- head(counts, 3)

# Let's multiply them
(mult.most <- prod(most.common$ID))

"
Oh? Now the elves want to find **thingamabobs**, **thingamajigs**, and **screws** -- guess what,
the rarest items! Easy peasy...
"

least.common <- tail(counts, 3)
(mult.least <- prod(least.common$ID))
