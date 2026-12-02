# Day 10

# https://adventofcode.com/2025/day/10

# Load Data

machines <- readLines("puzzle_data/advent_of_code_10.txt")

indicator_lights <- gsub("\\[(.*)\\].*", "\\1", machines)
indicator_lights_binaries <- gsub("#", "1", indicator_lights)
indicator_lights_binaries <- gsub("\\.", "0", indicator_lights_binaries)

indicator_lights_list <- strsplit(indicator_lights_binaries, "", fixed = TRUE)
indicator_lights_list <- purrr::map(indicator_lights_list, as.numeric)


buttons <- gsub(".*\\] (.*) \\{.*", "\\1", machines)

buttons_cleaned <- strsplit(gsub("\\(|\\)", "", buttons), " ")
buttons_cleaned <- purrr::map(
  buttons_cleaned,
  ~ strsplit(.x, ",")
)

# Part 1

all_min_button_presses <- purrr::map2_dbl(
  indicator_lights_list,
  buttons_cleaned,
  ~ find_min_button_presses(.x, .y)
)


solution_day_10_part_1 <- sum(all_min_button_presses)
