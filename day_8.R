# Day 8

# https://adventofcode.com/2025/day/8

# Load Data

all_points <- read.csv("puzzle_data/advent_of_code_8.csv", header = FALSE)

names(all_points) <- c("X", "Y", "Z")


# Prepare Data
point_matrix <- as.matrix(all_points)

ind = t(combn(nrow(point_matrix), 2))

distances <- apply(ind, 1, function(z) {
  sqrt(sum((point_matrix[z[1], ] - point_matrix[z[2], ])^2))
})

result <- cbind(data.frame(ind), distances) |>
  dplyr::arrange(distances)


# Part 1

init_cluster <- c()
clusters <- list(init_cluster)

for (i in 1:1000) {
  boxes <- c(result$X1[i], result$X2[i])

  within_cluster <- unlist(purrr::map(
    clusters,
    ~ ifelse(length(intersect(.x, boxes)) > 0, TRUE, FALSE)
  ))

  if (all(!within_cluster)) {
    clusters <- c(clusters, list(boxes))
  } else {
    which_clusters <- which(within_cluster)

    if (length(which_clusters) == 1) {
      clusters[[which_clusters]] <- unique(c(clusters[[which_clusters]], boxes))
    } else {
      new_cluster <- unique(unlist(clusters[which_clusters]))

      to_keep <- setdiff(1:length(clusters), which_clusters)

      clusters <- clusters[to_keep]

      clusters <- c(clusters, list(new_cluster))
    }
  }
}

cluster_sizes <- purrr::map_dbl(
  clusters,
  length
)

solution_day_8_part_1 <- prod(tail(sort(cluster_sizes), 3))


# Part 2

init_cluster <- c()
clusters <- list(init_cluster)

for (i in 1:nrow(result)) {
  boxes <- c(result$X1[i], result$X2[i])

  within_cluster <- unlist(purrr::map(
    clusters,
    ~ ifelse(length(intersect(.x, boxes)) > 0, TRUE, FALSE)
  ))

  n_unique_numbers <- length(unique(unlist(clusters)))
  left_over <- length(setdiff(boxes, unlist(clusters)))

  if (n_unique_numbers == nrow(all_points) - 1 & left_over == 1) {
    last_boxes_to_connect <- boxes
    break
  }

  if (all(!within_cluster)) {
    clusters <- c(clusters, list(boxes))

    clusters[sapply(clusters, is.null)] <- NULL
  } else {
    which_clusters <- which(within_cluster)

    if (length(which_clusters) == 1) {
      clusters[[which_clusters]] <- unique(c(clusters[[which_clusters]], boxes))
    } else {
      new_cluster <- unique(unlist(clusters[which_clusters]))

      to_keep <- setdiff(1:length(clusters), which_clusters)

      clusters <- clusters[to_keep]

      clusters <- c(clusters, list(new_cluster))
    }
  }
}

points_to_multiply <- all_points[last_boxes_to_connect, ]

solution_day_8_part_2 <- prod(points_to_multiply$X)
