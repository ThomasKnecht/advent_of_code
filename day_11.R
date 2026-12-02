# Day 11

# https://adventofcode.com/2025/day/11

# Load Data

server_rack_paths <- readLines("puzzle_data/advent_of_code_11.txt")

server_rack_paths_lists <- strsplit(server_rack_paths, ": ", fixed = TRUE)
server_paths_lists <- purrr::map(
  server_rack_paths_lists,
  ~ c(rack = .x[1], path = strsplit(.x[2], " "))
)


rack_names <- purrr::map_chr(server_rack_paths_lists, ~ .x[1])

names(server_paths_lists) <- rack_names

# Part 1

start_rack <- server_paths_lists$you


all_paths_to_out <- find_path(start_rack, server_paths_lists)


solution_day_11_part_1 <- unlist(all_paths_to_out)


# Part 2

start_rack <- server_paths_lists$svr

srv_paths_to_out <- find_path(start_rack, server_paths_lists)


srv_paths_to_out <- rrapply::rrapply(
  srv_paths_to_out,
  f = function(x, .xparents) .xparents
)

jep <- server_paths_lists$jef


test1 <- names(unlist(test))

test2 <- unique(gsub("\\d", "", test1))

"dac"
"fft"

"svr"
