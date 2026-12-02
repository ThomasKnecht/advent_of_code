find_path <- function(current_rack, server_paths_lists) {
  filtered_path_list <- server_paths_lists[
    !(names(server_paths_lists) %in% current_rack$rack)
  ]

  if (all(current_rack$path == "out")) {
    return(1)
  } else {
    downward_racks <- server_paths_lists[
      names(server_paths_lists) %in% current_rack$path
    ]

    n_paths <- purrr::map(downward_racks, ~ find_path(.x, filtered_path_list))

    return(n_paths)
  }
}
