using DataStructures
using Dictionaries
using StatsBase

input = readlines("./inputs/day_1.txt")
input = parse.(Int64, input)

# part 1

function multiply_three_most_represented(data)
    highest = mode(data)
    data_without_highest = data[findall(x -> x != highest, data)]
    second_highest = mode(data_without_highest)
    data_without_two_highest = data_without_highest[findall(x -> x != second_highest, data_without_highest)]
    third_highest = mode(data_without_two_highest)
    return(highest*second_highest*third_highest)
end

three_highest = multiply_three_most_represented(input)
print("product of most frequent: $three_highest \n")

# part 2

counts = countmap(input)
sorted_counts = sort(Dictionary(counts))
least_three = collect(keys(sorted_counts))[1:3]
product = prod(least_three)
print("product of least frequent: $product")

