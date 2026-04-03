if (!exists("mc_find_project_root", mode = "function")) {
  candidate_paths <- c(
    file.path(getwd(), "..", "utils", "paths.R"),
    file.path(getwd(), "src", "utils", "paths.R")
  )
  for (candidate in candidate_paths) {
    if (file.exists(candidate)) {
      source(candidate)
      break
    }
  }
}

if (exists("repo_root", inherits = TRUE)) {
  repo_root <- get("repo_root", inherits = TRUE)
} else {
  repo_root <- mc_find_project_root(getwd())
}

ml100k_dir <- file.path(repo_root, "data", "raw", "ml-100k")
if (!dir.exists(ml100k_dir)) {
  stop("MovieLens directory not found at: ", ml100k_dir)
}

library(tidyr)
library(dplyr)
library(Matrix)
library(ggplot2)

# Load the dataset
# the data is from the MovieLens 100K dataset
# https://grouplens.org/datasets/movielens/100k/
# The dataset contains 100,000 ratings from 943 users on 1682 movies

# user_info and item_info are used to store user and item information
user_info <- read.table(
  file.path(ml100k_dir, "u.user"),
  sep = "|",
  header = FALSE,
  col.names = c("user_id", "age", "gender", "occupation", "zip_code")
)

item_info <- read.table(
  file.path(ml100k_dir, "u.item"),
  sep = "|",
  quote = "",
  fill = TRUE,
  stringsAsFactors = FALSE,
  encoding = "latin1",
  col.names = c(
    "movie_id", "title", "release_date", "video_date", "imdb_url",
    "unknown", "Action", "Adventure", "Animation", "Children", "Comedy",
    "Crime", "Documentary", "Drama", "Fantasy", "FilmNoir", "Horror",
    "Musical", "Mystery", "Romance", "SciFi", "Thriller", "War", "Western"
  )
)

# The u.data file contains the ratings data
rating <- read.table(
  file.path(ml100k_dir, "u.data"),
  sep = "\t",
  col.names = c("user_id", "movie_id", "rating", "timestamp")
)

# Convert the rating data to a wide format
rating_matrix <- rating %>%
  select(user_id, movie_id, rating) %>%
  pivot_wider(
    names_from = movie_id,
    values_from = rating,
    values_fill = NA
  ) %>%
  as.data.frame()

# Convert the data frame to a matrix
rownames(rating_matrix) <- rating_matrix$user_id

# Remove the user_id column
rating_matrix <- rating_matrix[, -1]
rating_matrix <- as.matrix(rating_matrix)

# Count number of ratings per user and per movie
user_rating_counts <- rowSums(!is.na(rating_matrix))
movie_rating_counts <- colSums(!is.na(rating_matrix))

# Sort and select top users and movies with the most ratings
n_users <- 300
n_movies <- 400

top_users <- names(sort(user_rating_counts, decreasing = TRUE))[1:n_users]
top_movies <- names(sort(movie_rating_counts, decreasing = TRUE))[1:n_movies]

# Subset the matrix
rating_matrix_dense <- rating_matrix[top_users, top_movies]

# Check density
total_entries <- prod(dim(rating_matrix_dense))
non_na_entries <- sum(!is.na(rating_matrix_dense))
density <- non_na_entries / total_entries
# cat("Submatrix density:", round(density * 100, 2), "%\n")

# Check full matrix density
total_entries_full <- prod(dim(rating_matrix))
non_na_entries_full <- sum(!is.na(rating_matrix))
density_full <- non_na_entries_full / total_entries_full
# cat("Full matrix density:", round(density_full * 100, 2), "%\n")
