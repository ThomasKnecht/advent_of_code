find_min_button_presses <- function(indicator_lights, buttons) {
  buttons_numeric <- purrr::map(
    buttons,
    # index that starts at 1 (for R ;))
    ~ as.numeric(.x) + 1
  )
  button_index_vec <- 1:length(buttons_numeric)

  button_combinations <- get_all_possible_combinations(button_index_vec)

  number_of_button_presses <- purrr::map(
    button_combinations,
    ~ press_buttons(
      .x,
      indicator_lights,
      buttons_numeric
    )
  )

  smallest_count <- min(unlist(number_of_button_presses))

  return(smallest_count)
}


get_all_possible_combinations <- function(button_index_vec) {
  all_combinations <- purrr::map(
    button_index_vec,
    ~ create_combinations(button_index_vec, .x)
  )

  all_combinations <- unlist(all_combinations, recursive = FALSE)

  return(all_combinations)
}

create_combinations <- function(button_index_vec, n_selections) {
  combinations <- as.data.frame(t(combn(button_index_vec, n_selections)))

  combinations_split <- split(combinations, 1:nrow(combinations))
}


press_buttons <- function(button_combination, indicator_lights, buttons) {
  index_to_select <- as.numeric(button_combination[1, ])
  buttons_to_press <- buttons[index_to_select]

  counter <- 0

  zero_vec <- rep(0, length(indicator_lights))

  init_vec <- zero_vec
  for (i in 1:length(buttons_to_press)) {
    button_vector <- zero_vec

    button_vector[buttons_to_press[[i]]] <- 1

    new_combination <- init_vec + button_vector

    set_to_zero <- which(new_combination == 2)

    new_combination[set_to_zero] <- 0

    counter <- counter + 1

    if (identical(new_combination, indicator_lights)) {
      break
    } else {
      init_vec <- new_combination
    }
  }

  if (identical(new_combination, indicator_lights)) {
    return(counter)
  } else {
    NULL
  }
}
