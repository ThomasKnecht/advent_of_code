# Day 12

# https://adventofcode.com/2025/day/12

# Load Data

data <- readLines("puzzle_data/advent_of_code_12.txt")

present_shapes <- data[1:30]

areas <- data[31:length(data)]

where_to_split <- which(present_shapes == "")

presents <- list()
start <- 2

for (i in where_to_split) {
  present <- present_shapes[start:(i - 1)]

  present <- gsub("\\.", "0", present)
  present <- gsub("\\#", "1", present)
  present <- strsplit(present, "")
  present <- purrr::map(
    present,
    as.numeric
  )

  present_matrix <- matrix(unlist(present), nrow = 3, byrow = TRUE)

  presents <- c(presents, list(present_matrix))

  start <- i + 2
}


area_sizes <- gsub("(.*):.*", "\\1", areas)
area_sizes <- strsplit(area_sizes, "x")

area_sizes <- purrr::map(
  area_sizes,
  ~ data.frame(
    x = as.numeric(.x[1]),
    y = as.numeric(.x[2])
  )
) |>
  dplyr::bind_rows()

number_of_presents <- gsub(".*: (.*)", "\\1", areas)
number_of_presents <- strsplit(number_of_presents, " ")

number_of_presents <- purrr::map(
  number_of_presents,
  ~ data.frame(
    n_one = as.numeric(.x[1]),
    n_two = as.numeric(.x[2]),
    n_three = as.numeric(.x[3]),
    n_four = as.numeric(.x[4]),
    n_five = as.numeric(.x[5]),
    n_six = as.numeric(.x[6])
  )
) |>
  dplyr::bind_rows()

empty_area_per_present <- purrr::map(
  presents,
  ~ sum(.x)
)

empty_area_per_present_1 <- data.frame(
  empty_one = rep(empty_area_per_present[[1]], 1000),
  empty_two = rep(empty_area_per_present[[2]], 1000),
  empty_three = rep(empty_area_per_present[[3]], 1000),
  empty_four = rep(empty_area_per_present[[4]], 1000),
  empty_five = rep(empty_area_per_present[[5]], 1000),
  empty_six = rep(empty_area_per_present[[6]], 1000)
)


all_infos <- cbind(area_sizes, number_of_presents, empty_area_per_present_1) |>
  dplyr::mutate(
    total_area_size = x * y
  ) |>
  dplyr::mutate(
    number_of_total_presents = n_one + n_two + n_three + n_four + n_five + n_six
  ) |>
  dplyr::mutate(
    n_easy_fit_x = floor(x / 3),
    n_easy_fit_y = floor(y / 3),
  ) |>
  dplyr::mutate(
    total_easy_fit = n_easy_fit_x * n_easy_fit_y
  ) |>
  dplyr::mutate(
    id = 1:nrow(area_sizes)
  )

easy_fit_areas <- all_infos |>
  dplyr::filter(
    number_of_total_presents <= total_easy_fit
  )


not_easy_fit_areas <- all_infos |>
  dplyr::filter(
    number_of_total_presents > total_easy_fit
  )

test <- not_easy_fit_areas |>
  dplyr::select(
    -n_easy_fit_x,
    -n_easy_fit_y
  ) |>
  dplyr::select(
    dplyr::matches("id|n_|empty_")
  ) |>
  tidyr::pivot_longer(
    dplyr::matches("n_|empty_"),
    names_to = "typ",
    values_to = "values"
  ) |>
  dplyr::mutate(
    number = gsub(".*_(.*)", "\\1", typ),
    typ = gsub("(.*)_.*", "\\1", typ)
  ) |>
  tidyr::pivot_wider(
    names_from = typ,
    values_from = values
  ) |>
  dplyr::mutate(
    total = n * empty
  ) |>
  dplyr::group_by(
    id
  ) |>
  dplyr::summarise(
    total = sum(total)
  ) |>
  dplyr::ungroup()


not_easy_fit_areas <- not_easy_fit_areas |>
  dplyr::left_join(test, by = "id") |>
  dplyr::filter(total_area_size > total)
