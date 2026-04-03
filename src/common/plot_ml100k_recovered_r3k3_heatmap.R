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
dataset_scope <- tolower(trimws(Sys.getenv("MC_ML100K_SCOPE", "subset")))
if (!(dataset_scope %in% c("subset", "full"))) {
  stop("Unsupported MC_ML100K_SCOPE: ", dataset_scope, ". Use 'subset' or 'full'.")
}

if (dataset_scope == "full") {
  input_dir <- "data_hetero_full(r=3,k=3)"
  output_dir <- "plots_hetero_full(r=3,k=3)"
} else {
  input_dir <- "data_hetero(r=3,k=3)"
  output_dir <- "plots_hetero(r=3,k=3)"
}

input_path <- file.path(
  repo_root,
  "results",
  "ml100k",
  "heterogeneous",
  input_dir,
  "final_matrix_hetero.csv"
)
if (!file.exists(input_path)) {
  stop("Cannot find recovered matrix for r=3, k=3 at scope: ", dataset_scope)
}

recovered_matrix <- as.matrix(read.csv(input_path, check.names = FALSE))
recovered_clipped <- pmin(pmax(recovered_matrix, 1), 5)

n_users <- nrow(recovered_clipped)
n_movies <- ncol(recovered_clipped)

out_path <- file.path(
  repo_root,
  "results",
  "ml100k",
  "figures",
  output_dir,
  "E_tables_and_exports",
  "ml100k_recovered_heatmap_r3k3.png"
)
if (!dir.exists(dirname(out_path))) {
  dir.create(dirname(out_path), recursive = TRUE)
}

png(out_path, width = 1800, height = 1000, res = 150)
par(mar = c(4.1, 4.1, 4.5, 2.2), mgp = c(1.8, 0.5, 0), xpd = NA)

image(
  x = seq_len(n_movies),
  y = seq_len(n_users),
  z = t(recovered_clipped[n_users:1, , drop = FALSE]),
  col = c("#fff5b1", "#fed976", "#fd8d3c", "#f03b20", "#bd0026"),
  breaks = seq(0.5, 5.5, by = 1),
  xlab = "Movie ID",
  ylab = "User ID",
  xaxt = "n",
  yaxt = "n",
  useRaster = TRUE
)

title(main = "MovieLens 100K Recovered Heatmap (r=3, k=3)")

usr <- par("usr")
legend(
  x = usr[2],
  y = usr[4] + 0.10 * (usr[4] - usr[3]),
  xjust = 1,
  yjust = 1,
  legend = c("1", "2", "3", "4", "5"),
  fill = c("#fff5b1", "#fed976", "#fd8d3c", "#f03b20", "#bd0026"),
  border = NA,
  horiz = TRUE,
  x.intersp = 0.6,
  y.intersp = 0.8,
  bty = "n",
  cex = 0.8
)

dev.off()

quickstart_path <- file.path(
  repo_root,
  "results",
  "ml100k",
  "figures",
  output_dir,
  "00_quickstart",
  "ml100k_recovered_heatmap_r3k3.png"
)
if (!dir.exists(dirname(quickstart_path))) {
  dir.create(dirname(quickstart_path), recursive = TRUE)
}
file.copy(out_path, quickstart_path, overwrite = TRUE)

cat(sprintf("Saved figure to %s\n", out_path))
cat(sprintf("Raw range: [%.4f, %.4f]\n", min(recovered_matrix), max(recovered_matrix)))
