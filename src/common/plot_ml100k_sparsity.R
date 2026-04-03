get_script_dir <- function() {
  frame_files <- unlist(lapply(sys.frames(), function(frame) {
    ofile <- frame$ofile
    if (is.null(ofile)) {
      return(character(0))
    }
    as.character(ofile)
  }), use.names = FALSE)
  frame_files <- frame_files[nzchar(frame_files)]
  if (length(frame_files) > 0) {
    return(dirname(normalizePath(tail(frame_files, 1), mustWork = FALSE)))
  }

  file_arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  if (length(file_arg) > 0) {
    return(dirname(normalizePath(sub("^--file=", "", file_arg[1]))))
  }

  if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
    context_path <- rstudioapi::getActiveDocumentContext()$path
    if (nzchar(context_path)) {
      return(dirname(context_path))
    }
  }

  normalizePath(getwd())
}

script_dir <- get_script_dir()
source(file.path(script_dir, "..", "utils", "paths.R"))
repo_root <- mc_find_project_root(script_dir)

data_path <- file.path(repo_root, "data", "raw", "ml-100k", "u.data")
if (!file.exists(data_path)) {
  stop("Cannot find MovieLens 100K file at data/raw/ml-100k/u.data")
}

ratings <- read.table(
  data_path,
  sep = "\t",
  header = FALSE,
  col.names = c("user_id", "movie_id", "rating", "timestamp")
)

n_users <- max(ratings$user_id)
n_movies <- max(ratings$movie_id)

rating_matrix <- matrix(0L, nrow = n_users, ncol = n_movies)
rating_matrix[cbind(ratings$user_id, ratings$movie_id)] <- ratings$rating

density <- sum(rating_matrix > 0) / length(rating_matrix)
sparsity <- 1 - density

out_path <- file.path(repo_root, "results", "ml100k", "figures", "ml100k_sparsity_heatmap.png")
if (!dir.exists(dirname(out_path))) {
  dir.create(dirname(out_path), recursive = TRUE)
}

png(out_path, width = 1800, height = 1000, res = 150)
par(mar = c(5, 5, 5, 2))

image(
  x = seq_len(n_movies),
  y = seq_len(n_users),
  z = t(rating_matrix[n_users:1, , drop = FALSE]),
  col = c("#f2f2f2", "#fff5b1", "#fed976", "#fd8d3c", "#f03b20", "#bd0026"),
  breaks = seq(-0.5, 5.5, by = 1),
  xlab = "Movie ID",
  ylab = "User ID",
  xaxt = "n",
  yaxt = "n",
  useRaster = TRUE
)

title(main = "MovieLens 100K Observed-Entry Heatmap")
legend(
  "topright",
  legend = c("Missing", "1", "2", "3", "4", "5"),
  fill = c("#f2f2f2", "#fff5b1", "#fed976", "#fd8d3c", "#f03b20", "#bd0026"),
  border = NA,
  bty = "n",
  cex = 0.8
)

dev.off()

cat(sprintf("Saved figure to %s\n", out_path))
cat(sprintf("Users: %d, Movies: %d, Ratings: %d\n", n_users, n_movies, nrow(ratings)))
cat(sprintf("Density: %.6f, Sparsity: %.6f\n", density, sparsity))
