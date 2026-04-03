######### Heterogeneous ##########
##################################
##################################

# load the required libraries
library(ggplot2)
library(dplyr)
library(tidyr)
library(ggpubr)
library(ggrepel)
library(stringr)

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

# Get the directory where the current script is located
script_dir <- get_script_dir()
setwd(script_dir)
source(file.path("..", "utils", "paths.R"))
repo_root <- mc_find_project_root(script_dir)
source(file.path(repo_root, "src", "common", "data_preprocessing.R"))
setwd(script_dir)

format_movie_label <- function(title, max_chars = 32) {
  title <- ifelse(is.na(title) | title == "", "Unknown", title)
  str_trunc(title, width = max_chars)
}

prepare_movie_outliers <- function(movie_outliers, score_col, plot_label_n = 10,
                                   plot_chars = 24, panel_chars = 48) {
  ranked <- movie_outliers[order(movie_outliers[[score_col]], decreasing = TRUE), , drop = FALSE]
  ranked$outlier_rank <- seq_len(nrow(ranked))
  ranked$plot_label <- sprintf("%d. %s", ranked$outlier_rank, format_movie_label(ranked$title, plot_chars))
  ranked$panel_label <- sprintf("%02d. %s", ranked$outlier_rank, format_movie_label(ranked$title, panel_chars))
  ranked$label_on_plot <- ranked$outlier_rank <= min(plot_label_n, nrow(ranked))
  ranked
}

make_movie_label_panel <- function(label_df, panel_title = "Movie Outliers") {
  if (nrow(label_df) == 0) {
    return(ggplot() + theme_void())
  }

  panel_df <- data.frame(
    x = 0,
    y = rev(seq_len(nrow(label_df))),
    label = rev(label_df$panel_label),
    stringsAsFactors = FALSE
  )
  text_size <- if (nrow(label_df) > 20) 2.8 else 3.1

  ggplot(panel_df, aes(x = x, y = y, label = label)) +
    geom_text(hjust = 0, size = text_size, lineheight = 0.95) +
    coord_cartesian(xlim = c(0, 1), ylim = c(0.5, nrow(panel_df) + 0.5), clip = "off") +
    labs(title = panel_title) +
    theme_void() +
    theme(
      text = element_text(color = "black"),
      panel.background = element_rect(fill = "white", color = NA),
      plot.background = element_rect(fill = "white", color = NA),
      plot.title = element_text(hjust = 0, size = 10, face = "bold"),
      plot.margin = margin(10, 10, 10, 10)
    )
}

save_movie_plot_with_panel <- function(main_plot, label_df, filename,
                                       panel_title = "Movie Outliers",
                                       widths = c(2.4, 1.6), width = 14, height = 8.5) {
  combined_plot <- ggarrange(
    main_plot,
    make_movie_label_panel(label_df, panel_title = panel_title),
    ncol = 2,
    widths = widths
  )
  ggsave(filename, combined_plot, width = width, height = height, bg = "white")
}

classify_plot_artifact <- function(filename) {
  if (grepl("^(loss_history_hetero|grad_X_norms_hetero|grad_Y_norms_hetero|gradient_norms_hetero).*\\.png$", filename)) {
    return("A_training_diagnostics")
  }
  if (grepl("^(PCA_UserMatrix_|Occupation_Distribution_).*\\.(png|csv)$", filename)) {
    return("B_user_preference")
  }
  if (grepl("^(PCA_MovieMatrix_|Genre_Distribution_).*\\.(png|csv)$", filename)) {
    return("C_movie_preference")
  }
  if (grepl("^(PCA_MovieMissingness_|PCA_UserMissingness_|P_Heterogeneous_|P_User_PC1_Histogram).*\\.png$", filename)) {
    return("D_missingness_pattern")
  }
  if (grepl("^(ml100k_recovered_heatmap_r3k3|grouped_occupations_breakdown_|occupation_distribution_|movie_colored_points_missingness_space|user_preference_outliers_top25|movie_preference_outliers_top30).*\\.(png|csv)$", filename)) {
    return("E_tables_and_exports")
  }
  return(NA_character_)
}

prune_user_preference_folder <- function(plot_folder) {
  b_dir <- file.path(plot_folder, "B_user_preference")
  if (!dir.exists(b_dir)) {
    return(invisible(NULL))
  }

  keep_files <- c(
    sprintf("Occupation_Distribution_High_AllOccupations_highlighted(r=%d,k=%d).png", r, k),
    sprintf("Occupation_Distribution_Low_AllOccupations_highlighted(r=%d,k=%d).png", r, k),
    sprintf("PCA_UserMatrix_HighRating_MainSlide(r=%d,k=%d).png", r, k),
    sprintf("PCA_UserMatrix_HighRating_OccupationDistribution(r=%d,k=%d).png", r, k),
    sprintf("PCA_UserMatrix_HighRatingFraction(r=%d,k=%d).png", r, k),
    sprintf("PCA_UserMatrix_LowRatingFraction(r=%d,k=%d).png", r, k),
    sprintf("PCA_UserMatrix_RatingSD(r=%d,k=%d).png", r, k)
  )

  b_files <- list.files(b_dir, full.names = TRUE, recursive = FALSE)
  if (length(b_files) == 0) {
    return(invisible(NULL))
  }
  b_files <- b_files[file.info(b_files)$isdir == FALSE]
  extras <- b_files[!(basename(b_files) %in% keep_files)]
  if (length(extras) == 0) {
    return(invisible(NULL))
  }

  archive_dir <- file.path(
    repo_root,
    "archive",
    "temp_reports",
    "plots_hetero_excluded_b_user_preference_auto",
    basename(plot_folder)
  )
  dir.create(archive_dir, recursive = TRUE, showWarnings = FALSE)

  for (src in extras) {
    dst <- file.path(archive_dir, basename(src))
    if (file.exists(dst)) {
      file.remove(dst)
    }
    ok <- file.rename(src, dst)
    if (!ok) {
      copied <- file.copy(src, dst, overwrite = TRUE)
      if (copied) {
        file.remove(src)
      }
    }
  }
}

organize_plot_folder <- function(plot_folder) {
  category_dirs <- c(
    "00_quickstart",
    "A_training_diagnostics",
    "B_user_preference",
    "C_movie_preference",
    "D_missingness_pattern",
    "E_tables_and_exports"
  )
  for (dir_name in category_dirs) {
    dir.create(file.path(plot_folder, dir_name), recursive = TRUE, showWarnings = FALSE)
  }

  root_files <- list.files(plot_folder, full.names = TRUE, recursive = FALSE)
  root_files <- root_files[file.info(root_files)$isdir == FALSE]
  root_basenames <- basename(root_files)

  keep_in_root <- c("README.md", "CLASSIFICATION_MAP.md")
  movable_idx <- !(root_basenames %in% keep_in_root)
  root_files <- root_files[movable_idx]
  root_basenames <- root_basenames[movable_idx]

  for (i in seq_along(root_files)) {
    src <- root_files[i]
    fname <- root_basenames[i]
    category <- classify_plot_artifact(fname)
    if (is.na(category)) {
      next
    }
    dst <- file.path(plot_folder, category, fname)
    if (file.exists(dst)) {
      file.remove(dst)
    }
    ok <- file.rename(src, dst)
    if (!ok) {
      copied <- file.copy(src, dst, overwrite = TRUE)
      if (copied) {
        file.remove(src)
      }
    }
  }

  quickstart_files <- c(
    "loss_history_hetero(r=%d,k=%d).png",
    "gradient_norms_hetero(r=%d,k=%d).png",
    "ml100k_recovered_heatmap_r3k3.png",
    "PCA_UserMatrix_HighRating_MainSlide(r=%d,k=%d).png",
    "PCA_MovieMatrix_HighLow_MainSlide(r=%d,k=%d).png",
    "PCA_UserMissingness_HighLow_MainSlide(r=%d,k=%d).png",
    "PCA_MovieMissingness_HighLow_MainSlide(r=%d,k=%d).png",
    "P_Heterogeneous_User_PreferenceOutliers_WithHighRatingFraction(r=%d,k=%d).png",
    "P_Heterogeneous_Movie_Outliers(r=%d,k=%d).png"
  )
  quickstart_dir <- file.path(plot_folder, "00_quickstart")

  resolve_file <- function(fname) {
    candidate_dirs <- c(
      "A_training_diagnostics",
      "B_user_preference",
      "C_movie_preference",
      "D_missingness_pattern",
      "E_tables_and_exports",
      "."
    )
    for (d in candidate_dirs) {
      p <- file.path(plot_folder, d, fname)
      if (file.exists(p)) {
        return(p)
      }
    }
    return(NA_character_)
  }

  for (pattern in quickstart_files) {
    fname <- if (grepl("%d", pattern)) sprintf(pattern, r, k) else pattern
    src <- resolve_file(fname)
    if (!is.na(src)) {
      file.copy(src, file.path(quickstart_dir, fname), overwrite = TRUE)
    }
  }

  # Keep B_user_preference concise for slide-oriented workflow.
  prune_user_preference_folder(plot_folder)

  counts <- sapply(category_dirs, function(d) {
    length(list.files(file.path(plot_folder, d), recursive = FALSE))
  }, USE.NAMES = TRUE)

  map_lines <- c(
    "# Classification Map (Auto-organized by Plotting.R)",
    "",
    "- Rule: root-level artifacts are moved into category folders after plotting.",
    "- Originals are organized, not deleted.",
    "",
    "## Folders",
    "- `00_quickstart/`: first-pass key figures",
    "- `A_training_diagnostics/`: loss and gradient diagnostics",
    "- `B_user_preference/`: user-space PCA and occupation analyses",
    "- `C_movie_preference/`: movie-space PCA and genre analyses",
    "- `D_missingness_pattern/`: missingness-space (`P_appro`) analyses",
    "- `E_tables_and_exports/`: CSV outputs and summary heatmap",
    "",
    "## Counts",
    sprintf("- 00_quickstart: %d files", counts[["00_quickstart"]]),
    sprintf("- A_training_diagnostics: %d files", counts[["A_training_diagnostics"]]),
    sprintf("- B_user_preference: %d files", counts[["B_user_preference"]]),
    sprintf("- C_movie_preference: %d files", counts[["C_movie_preference"]]),
    sprintf("- D_missingness_pattern: %d files", counts[["D_missingness_pattern"]]),
    sprintf("- E_tables_and_exports: %d files", counts[["E_tables_and_exports"]])
  )
  writeLines(map_lines, con = file.path(plot_folder, "CLASSIFICATION_MAP.md"))
}

all_dirs <- list.dirs(
  path = file.path(repo_root, "results", "ml100k", "heterogeneous"),
  recursive = FALSE,
  full.names = TRUE
)
hetero_dirs <- all_dirs[grepl("^data_hetero(_full)?\\(r=\\d+,k=\\d+\\)$", basename(all_dirs))]
plot_scope <- tolower(trimws(Sys.getenv("MC_HETERO_PLOT_SCOPE", "all")))
if (!(plot_scope %in% c("all", "subset", "full"))) {
  stop("Unsupported MC_HETERO_PLOT_SCOPE: ", plot_scope, ". Use 'all', 'subset', or 'full'.")
}
if (plot_scope == "subset") {
  hetero_dirs <- hetero_dirs[!grepl("^data_hetero_full\\(", basename(hetero_dirs))]
}
if (plot_scope == "full") {
  hetero_dirs <- hetero_dirs[grepl("^data_hetero_full\\(", basename(hetero_dirs))]
}
message("Plot scope: ", plot_scope, " | folders: ", length(hetero_dirs))

for (folder in hetero_dirs) {
  message("Processing folder: ", folder)
  
  folder_base <- basename(folder)
  matches <- str_match(folder_base, "^data_hetero(_full)?\\(r=(\\d+),k=(\\d+)\\)$")
  is_full_scope <- identical(matches[2], "_full")
  r <- as.integer(matches[3])
  k <- as.integer(matches[4])
  scope_tag <- if (is_full_scope) "full" else "subset"
  rating_matrix_ref <- if (is_full_scope) rating_matrix else rating_matrix_dense
  plot_prefix <- if (is_full_scope) "plots_hetero_full" else "plots_hetero"
  message("Detected MovieLens scope: ", scope_tag)
  
  rdata_path <- file.path(folder, "GD_hetero.RData")
  if (!file.exists(rdata_path)) {
    warning("Missing GD_hetero.RData in ", folder)
    next
  }
  load(rdata_path)
  
  plot_folder <- file.path(
    repo_root,
    "results",
    "ml100k",
    "figures",
    sprintf("%s(r=%d,k=%d)", plot_prefix, r, k)
  )
  if (!dir.exists(plot_folder)) dir.create(plot_folder, recursive = TRUE)
  
  # plot loss history, gradient norms
  png(file.path(plot_folder, sprintf("loss_history_hetero(r=%d,k=%d).png", r, k)))
  plot(GD_hetero$loss_history, type = "l", col = "blue", 
       xlab = "Iteration", ylab = "Loss", 
       main = "Loss", log = "y", lwd = 2)
  abline(h = 0, col = "red", lty = 2)
  grid()
  dev.off()
  png(file.path(plot_folder, sprintf("grad_X_norms_hetero(r=%d,k=%d).png", r, k)))
  plot(GD_hetero$grad_X_norms, type = "l", col = "darkgreen", 
       xlab = "Iteration", ylab = "||grad_X||_F", 
       main = "Gradient of X (F norm)", log = "y", lwd = 2)
  grid()
  dev.off()
  png(file.path(plot_folder, sprintf("grad_Y_norms_hetero(r=%d,k=%d).png", r, k)))
  plot(GD_hetero$grad_Y_norms, type = "l", col = "purple", 
       xlab = "Iteration", ylab = "||grad_Y||_F", 
       main = "Gradient of Y (F norm)", log = "y", lwd = 2)
  grid()
  dev.off()
  png(file.path(plot_folder, sprintf("gradient_norms_hetero(r=%d,k=%d).png", r, k)))
  plot(GD_hetero$grad_X_norms, type = "l", col = "darkgreen", 
       xlab = "Iteration", ylab = "Gradient Norm", 
       main = "Gradient Norms Over Iterations", 
       log = "y", lwd = 2, ylim = range(c(GD_hetero$grad_X_norms, GD_hetero$grad_Y_norms)))
  lines(GD_hetero$grad_Y_norms, col = "purple", lwd = 2)
  legend("topright", legend = c("||grad_X||_F", "||grad_Y||_F"), 
         col = c("darkgreen", "purple"), lty = 1, lwd = 2)
  grid()
  dev.off()
  
  
  ################################################################
  
  completed_matrix <- GD_hetero$X %*% t(GD_hetero$Y)
  # No centering needed - data is intrinsically low rank
  svd_result <- svd(completed_matrix)
  
  user_scores <- svd_result$u %*% diag(sqrt(svd_result$d))
  movie_scores <- svd_result$v %*% diag(sqrt(svd_result$d))
  
  ################################################################
  
  ##################################
  ############################
  ## Preference-Space PCA (Recovered Matrix)
  ############################
  user_pc_df <- as.data.frame(user_scores[, 1:min(2, ncol(user_scores)), drop = FALSE])
  if (ncol(user_pc_df) == 1) {
    user_pc_df$V2 <- 0
  }
  colnames(user_pc_df)[1:2] <- c("PC1", "PC2")
  user_pc_df$user_id <- as.integer(rownames(rating_matrix_ref))
  
  user_df <- user_pc_df
  user_df$high_rating_fraction <- rowMeans(completed_matrix >= 4)
  user_df$low_rating_fraction <- rowMeans(completed_matrix <= 2)
  user_df$rating_sd <- apply(completed_matrix, 1, sd)
  user_df <- left_join(user_df, user_info[, c("user_id", "occupation", "age", "gender", "zip_code")], by = "user_id")
  user_df$occupation <- ifelse(is.na(user_df$occupation) | user_df$occupation == "", "Unknown", user_df$occupation)
  high_rating_threshold <- as.numeric(quantile(user_df$high_rating_fraction, 0.8, na.rm = TRUE))
  user_df$high_rating_group <- user_df$high_rating_fraction >= high_rating_threshold
  high_rating_user_df <- user_df %>% filter(high_rating_group)
  low_rating_threshold <- as.numeric(quantile(user_df$low_rating_fraction, 0.8, na.rm = TRUE))
  user_df$low_rating_group <- user_df$low_rating_fraction >= low_rating_threshold
  low_rating_user_df <- user_df %>% filter(low_rating_group)
  
  top_occupations <- user_df %>%
    count(occupation, sort = TRUE) %>%
    slice_head(n = 5) %>%
    pull(occupation)
  grouped_occupation_label <- "Other occupations"
  rare_occupations <- sort(setdiff(unique(user_df$occupation), top_occupations))
  user_df$highlight_occupation <- ifelse(user_df$occupation %in% top_occupations, user_df$occupation, grouped_occupation_label)
  highlight_levels <- c(sort(setdiff(unique(user_df$highlight_occupation), grouped_occupation_label)), grouped_occupation_label)
  highlight_levels <- highlight_levels[highlight_levels %in% unique(user_df$highlight_occupation)]
  user_df$highlight_occupation <- factor(user_df$highlight_occupation, levels = highlight_levels)
  user_df$distance <- sqrt(user_df$PC1^2 + user_df$PC2^2)
  user_top_outliers <- user_df %>% arrange(desc(distance)) %>% slice_head(n = 25)
  
  write.csv(
    user_top_outliers[, c("user_id", "age", "gender", "occupation", "zip_code", "PC1", "PC2", "distance", "high_rating_fraction", "low_rating_fraction", "rating_sd")],
    file.path(plot_folder, "user_preference_outliers_top25.csv"),
    row.names = FALSE
  )
  
  user_base_theme <- theme_minimal(base_size = 12) +
    theme(
      panel.grid.minor = element_blank(),
      legend.position = "right",
      plot.title = element_text(face = "bold"),
      plot.background = element_rect(fill = "white", color = NA)
    )
  
  p_user_highlighted <- ggplot(user_df, aes(x = PC1, y = PC2)) +
    geom_point(color = "#d9d9d9", size = 1.7, alpha = 0.8) +
    geom_point(
      data = high_rating_user_df,
      inherit.aes = FALSE,
      aes(x = PC1, y = PC2),
      color = "#8b1a1a",
      size = 2.0,
      alpha = 0.95
    ) +
    labs(
      title = "User Preference Space: High-Rating Users",
      subtitle = "Highlighted points: users with high-rating fraction in the top 20%",
      x = "PC1", y = "PC2"
    ) +
    user_base_theme +
    theme(legend.position = "none")
  if (nrow(high_rating_user_df) >= 3) {
    p_user_highlighted <- p_user_highlighted +
      stat_ellipse(
        data = high_rating_user_df,
        inherit.aes = FALSE,
        aes(x = PC1, y = PC2),
        linetype = "dashed",
        color = "#8b1a1a",
        linewidth = 0.6,
        level = 0.8
      )
  }
  ggsave(file.path(plot_folder, sprintf("PCA_UserMatrix_HighRatingHighlighted(r=%d,k=%d).png", r, k)), p_user_highlighted, width = 9, height = 6.5, bg = "white")

  p_user_main_slide <- ggplot(user_df, aes(x = PC1, y = PC2)) +
    geom_point(color = "#efefef", size = 1.6, alpha = 0.45) +
    geom_point(
      data = low_rating_user_df,
      inherit.aes = FALSE,
      aes(x = PC1, y = PC2, color = "Low-rating users (rating 1-2)"),
      size = 2.4,
      alpha = 0.96
    ) +
    geom_point(
      data = high_rating_user_df,
      inherit.aes = FALSE,
      aes(x = PC1, y = PC2, color = "High-rating users (rating 4-5)"),
      size = 2.4,
      alpha = 0.98
    ) +
    scale_color_manual(
      values = c(
        "High-rating users (rating 4-5)" = "#8b1a1a",
        "Low-rating users (rating 1-2)" = "#f4a3a3"
      ),
      breaks = c("High-rating users (rating 4-5)", "Low-rating users (rating 1-2)"),
      name = NULL
    ) +
    labs(
      title = "High- and Low-Rating Users in Preference Space",
      x = "PC1", y = "PC2"
    ) +
    user_base_theme +
    theme(
      legend.position = "top",
      legend.justification = "center",
      legend.direction = "horizontal",
      legend.box.just = "center",
      legend.background = element_rect(fill = "transparent", color = NA),
      legend.key = element_rect(fill = "transparent", color = NA),
      panel.grid.major = element_blank(),
      panel.grid.minor = element_blank(),
      plot.title = element_text(face = "bold", hjust = 0.5),
      axis.title = element_text(color = "black"),
      axis.text = element_text(color = "black"),
      axis.line = element_line(color = "#4d4d4d", linewidth = 0.5),
      axis.ticks = element_line(color = "#4d4d4d")
    ) +
    guides(color = guide_legend(nrow = 1, byrow = TRUE, override.aes = list(size = 3, alpha = 1)))
  ggsave(file.path(plot_folder, sprintf("PCA_UserMatrix_HighRating_MainSlide(r=%d,k=%d).png", r, k)), p_user_main_slide, width = 9, height = 6.5, bg = "white")

  focus_occupation_levels <- sort(unique(c(high_rating_user_df$occupation, low_rating_user_df$occupation)))
  focus_occ_palette <- setNames(
    grDevices::hcl.colors(length(focus_occupation_levels), palette = "Dark 3"),
    focus_occupation_levels
  )
  focus_user_df <- bind_rows(
    high_rating_user_df %>% mutate(rating_group = "High-rating (Top 20%)"),
    low_rating_user_df %>% mutate(rating_group = "Low-rating (Top 20%)")
  )
  p_user_high_occ_dist <- ggplot(user_df, aes(x = PC1, y = PC2)) +
    geom_point(color = "#d9d9d9", size = 1.5, alpha = 0.3) +
    geom_point(
      data = focus_user_df,
      aes(color = occupation, shape = rating_group),
      size = 2.6,
      alpha = 0.95
    ) +
    scale_color_manual(values = focus_occ_palette, drop = TRUE) +
    scale_shape_manual(values = c("High-rating (Top 20%)" = 16, "Low-rating (Top 20%)" = 17)) +
    labs(
      title = "User Preference Space: Occupation Distribution Among High/Low-Rating Users",
      subtitle = "Grey points = all users; circles = top 20% high-rating users; triangles = top 20% low-rating users",
      x = "PC1", y = "PC2", color = "Occupation", shape = "Rating Group"
    ) +
    user_base_theme +
    guides(
      color = guide_legend(override.aes = list(size = 3, alpha = 1)),
      shape = guide_legend(override.aes = list(size = 3, alpha = 1))
    )
  ggsave(file.path(plot_folder, sprintf("PCA_UserMatrix_HighRating_OccupationDistribution(r=%d,k=%d).png", r, k)), p_user_high_occ_dist, width = 9, height = 6.5, bg = "white")
  
  p_user_high_frac <- ggplot(user_df, aes(x = PC1, y = PC2, color = high_rating_fraction)) +
    geom_point(size = 1.9, alpha = 0.9) +
    scale_color_gradient(low = "#f7fcf5", high = "#005a32") +
    labs(
      title = sprintf("User Preference Space (Recovered Matrix): High-Rating Tendency (r=%d,k=%d)", r, k),
      subtitle = "Recovered matrix based; color = fraction of recovered scores >= 4",
      x = "PC1", y = "PC2", color = "High Rating Fraction"
    ) +
    user_base_theme
  ggsave(file.path(plot_folder, sprintf("PCA_UserMatrix_HighRatingFraction(r=%d,k=%d).png", r, k)), p_user_high_frac, width = 9, height = 6.5, bg = "white")

  p_user_low_frac <- ggplot(user_df, aes(x = PC1, y = PC2, color = low_rating_fraction)) +
    geom_point(size = 1.9, alpha = 0.9) +
    scale_color_gradient(low = "#f7fbff", high = "#08306b") +
    labs(
      title = sprintf("User Preference Space (Recovered Matrix): Low-Rating Tendency (r=%d,k=%d)", r, k),
      subtitle = "Recovered matrix based; color = fraction of recovered scores <= 2",
      x = "PC1", y = "PC2", color = "Low Rating Fraction"
    ) +
    user_base_theme
  ggsave(file.path(plot_folder, sprintf("PCA_UserMatrix_LowRatingFraction(r=%d,k=%d).png", r, k)), p_user_low_frac, width = 9, height = 6.5, bg = "white")
  
  p_user_sd <- ggplot(user_df, aes(x = PC1, y = PC2, color = rating_sd)) +
    geom_point(size = 1.9, alpha = 0.9) +
    scale_color_gradient(low = "#1a9850", high = "#d73027") +
    labs(
      title = sprintf("User PCA from Recovered Matrix: Rating SD (r=%d,k=%d)", r, k),
      subtitle = "Recovered matrix based; color = user recovered rating standard deviation",
      x = "PC1", y = "PC2", color = "Rating SD"
    ) +
    user_base_theme
  ggsave(file.path(plot_folder, sprintf("PCA_UserMatrix_RatingSD(r=%d,k=%d).png", r, k)), p_user_sd, width = 9, height = 6.5, bg = "white")
  
  p_user_occ <- ggplot(user_df, aes(x = PC1, y = PC2, color = highlight_occupation)) +
    geom_point(size = 1.9, alpha = 0.85) +
    scale_color_brewer(palette = "Set2", drop = FALSE) +
    labs(
      title = "User Preference Space: Occupation Structure",
      subtitle = "Color = Top 5 occupations + Other occupations",
      x = "PC1", y = "PC2", color = "Occupation"
    ) +
    user_base_theme +
    guides(color = guide_legend(override.aes = list(size = 3, alpha = 1)))
  ggsave(file.path(plot_folder, sprintf("PCA_UserMatrix_Occupation_Top5(r=%d,k=%d).png", r, k)), p_user_occ, width = 9, height = 6.5, bg = "white")

  occupation_group_levels <- unique(c(top_occupations, grouped_occupation_label))
  extreme_user_df <- bind_rows(
    low_rating_user_df %>% mutate(rating_group = "Low-rating users"),
    high_rating_user_df %>% mutate(rating_group = "High-rating users")
  ) %>%
    mutate(
      occupation_grouped = ifelse(occupation %in% top_occupations, occupation, grouped_occupation_label),
      rating_group = factor(rating_group, levels = c("Low-rating users", "High-rating users"))
    )

  occupation_dist_df <- extreme_user_df %>%
    count(rating_group, occupation_grouped, name = "count") %>%
    complete(rating_group, occupation_grouped = occupation_group_levels, fill = list(count = 0)) %>%
    group_by(rating_group) %>%
    mutate(proportion = count / sum(count)) %>%
    ungroup()

  occupation_order <- occupation_dist_df %>%
    filter(rating_group == "High-rating users") %>%
    arrange(desc(proportion), occupation_grouped) %>%
    pull(occupation_grouped)
  occupation_dist_df$occupation_grouped <- factor(
    occupation_dist_df$occupation_grouped,
    levels = rev(occupation_order)
  )

  p_occ_dist_extreme <- ggplot(occupation_dist_df, aes(x = proportion, y = occupation_grouped, fill = rating_group)) +
    geom_col(width = 0.72) +
    facet_wrap(~rating_group, nrow = 1) +
    scale_fill_manual(values = c("Low-rating users" = "#f4a3a3", "High-rating users" = "#8b1a1a"), guide = "none") +
    scale_x_continuous(
      labels = scales::label_percent(accuracy = 1),
      expand = expansion(mult = c(0, 0.05))
    ) +
    labs(
      title = "Occupation Distribution Among Extreme Rating Users",
      subtitle = "Left: top 20% low-rating users; Right: top 20% high-rating users",
      x = "Proportion",
      y = NULL
    ) +
    theme_minimal(base_size = 13) +
    theme(
      panel.grid.minor = element_blank(),
      panel.grid.major.y = element_blank(),
      strip.text = element_text(face = "bold", size = 12),
      plot.title = element_text(face = "bold"),
      plot.background = element_rect(fill = "white", color = NA),
      panel.spacing = unit(1.2, "lines")
    )
  ggsave(
    file.path(plot_folder, sprintf("Occupation_Distribution_High_vs_Low_Fixed(r=%d,k=%d).png", r, k)),
    p_occ_dist_extreme,
    width = 11,
    height = 6.5,
    bg = "white"
  )

  write.csv(
    occupation_dist_df %>%
      mutate(
        rating_group = as.character(rating_group),
        occupation_grouped = as.character(occupation_grouped)
      ),
    file.path(plot_folder, sprintf("occupation_distribution_high_vs_low(r=%d,k=%d).csv", r, k)),
    row.names = FALSE
  )

  all_occupation_levels <- sort(unique(user_df$occupation))
  occupation_dist_all_df <- bind_rows(
    low_rating_user_df %>% mutate(rating_group = "Low-rating users"),
    high_rating_user_df %>% mutate(rating_group = "High-rating users")
  ) %>%
    mutate(rating_group = factor(rating_group, levels = c("Low-rating users", "High-rating users"))) %>%
    count(rating_group, occupation, name = "count") %>%
    complete(rating_group, occupation = all_occupation_levels, fill = list(count = 0)) %>%
    group_by(rating_group) %>%
    mutate(proportion = count / sum(count)) %>%
    ungroup()

  occupation_dist_low_df <- occupation_dist_all_df %>%
    filter(rating_group == "Low-rating users") %>%
    filter(count > 0) %>%
    arrange(desc(count), occupation)
  low_top5_occupations <- as.character(occupation_dist_low_df$occupation[1:min(5, nrow(occupation_dist_low_df))])
  occupation_dist_low_df <- occupation_dist_low_df %>%
    mutate(top5_flag = ifelse(occupation %in% low_top5_occupations, "Top 5 in low-rating users", "Other occupations"))
  occupation_dist_low_df$occupation <- factor(occupation_dist_low_df$occupation, levels = rev(occupation_dist_low_df$occupation))
  label_bold_top <- function(labels, top_labels) {
    labels <- as.character(labels)
    safe_labels <- gsub("'", "\\\\'", labels)
    parse(text = ifelse(
      labels %in% top_labels,
      sprintf("bold('%s')", safe_labels),
      sprintf("'%s'", safe_labels)
    ))
  }

  p_occ_dist_low <- ggplot(occupation_dist_low_df, aes(x = count, y = occupation)) +
    geom_col(width = 0.72, fill = "#f4a3a3") +
    scale_y_discrete(labels = function(x) label_bold_top(x, low_top5_occupations)) +
    labs(
      title = "Occupation Distribution: Low-rating users (All Occupations)",
      subtitle = "Top 20% low-rating users; occupations sorted by count (descending)",
      x = "Count",
      y = NULL
    ) +
    theme_minimal(base_size = 13) +
    theme(
      panel.grid.minor = element_blank(),
      panel.grid.major.y = element_blank(),
      plot.title = element_text(face = "bold"),
      plot.background = element_rect(fill = "white", color = NA)
    )
  ggsave(
    file.path(plot_folder, sprintf("Occupation_Distribution_Low_AllOccupations(r=%d,k=%d).png", r, k)),
    p_occ_dist_low,
    width = 8.5,
    height = 9,
    bg = "white"
  )

  p_occ_dist_low_highlighted <- ggplot(occupation_dist_low_df, aes(x = count, y = occupation, alpha = top5_flag)) +
    geom_col(width = 0.72, fill = "#f4a3a3") +
    scale_alpha_manual(values = c("Top 5 in low-rating users" = 1.0, "Other occupations" = 0.25), guide = "none") +
    scale_y_discrete(labels = function(x) label_bold_top(x, low_top5_occupations)) +
    labs(
      title = "Low-rating User Occupation Distribution",
      x = "Count",
      y = NULL
    ) +
    theme_minimal(base_size = 13) +
    theme(
      panel.grid.minor = element_blank(),
      panel.grid.major.y = element_blank(),
      panel.grid.major.x = element_blank(),
      plot.title = element_text(face = "bold", hjust = 0.5),
      plot.background = element_rect(fill = "white", color = NA),
      axis.text.y = element_text(size = 17),
      axis.title.x = element_blank(),
      axis.text.x = element_blank(),
      axis.ticks.x = element_blank()
    )
  ggsave(
    file.path(plot_folder, sprintf("Occupation_Distribution_Low_AllOccupations_highlighted(r=%d,k=%d).png", r, k)),
    p_occ_dist_low_highlighted,
    width = 16,
    height = 6,
    bg = "white"
  )

  occupation_dist_high_df <- occupation_dist_all_df %>%
    filter(rating_group == "High-rating users") %>%
    filter(count > 0) %>%
    arrange(desc(count), occupation)
  high_top5_occupations <- as.character(occupation_dist_high_df$occupation[1:min(5, nrow(occupation_dist_high_df))])
  occupation_dist_high_df <- occupation_dist_high_df %>%
    mutate(top5_flag = ifelse(occupation %in% high_top5_occupations, "Top 5 in high-rating users", "Other occupations"))
  occupation_dist_high_df$occupation <- factor(occupation_dist_high_df$occupation, levels = rev(occupation_dist_high_df$occupation))

  p_occ_dist_high <- ggplot(occupation_dist_high_df, aes(x = count, y = occupation)) +
    geom_col(width = 0.72, fill = "#8b1a1a") +
    scale_y_discrete(labels = function(x) label_bold_top(x, high_top5_occupations)) +
    labs(
      title = "Occupation Distribution: High-rating users (All Occupations)",
      subtitle = "Top 20% high-rating users; occupations sorted by count (descending)",
      x = "Count",
      y = NULL
    ) +
    theme_minimal(base_size = 13) +
    theme(
      panel.grid.minor = element_blank(),
      panel.grid.major.y = element_blank(),
      plot.title = element_text(face = "bold"),
      plot.background = element_rect(fill = "white", color = NA)
    )
  ggsave(
    file.path(plot_folder, sprintf("Occupation_Distribution_High_AllOccupations(r=%d,k=%d).png", r, k)),
    p_occ_dist_high,
    width = 8.5,
    height = 9,
    bg = "white"
  )

  p_occ_dist_high_highlighted <- ggplot(occupation_dist_high_df, aes(x = count, y = occupation, alpha = top5_flag)) +
    geom_col(width = 0.72, fill = "#8b1a1a") +
    scale_alpha_manual(values = c("Top 5 in high-rating users" = 1.0, "Other occupations" = 0.25), guide = "none") +
    scale_y_discrete(labels = function(x) label_bold_top(x, high_top5_occupations)) +
    labs(
      title = "High-rating User Occupation Distribution",
      x = "Count",
      y = NULL
    ) +
    theme_minimal(base_size = 13) +
    theme(
      panel.grid.minor = element_blank(),
      panel.grid.major.y = element_blank(),
      panel.grid.major.x = element_blank(),
      plot.title = element_text(face = "bold", hjust = 0.5),
      plot.background = element_rect(fill = "white", color = NA),
      axis.text.y = element_text(size = 17),
      axis.title.x = element_blank(),
      axis.text.x = element_blank(),
      axis.ticks.x = element_blank()
    )
  ggsave(
    file.path(plot_folder, sprintf("Occupation_Distribution_High_AllOccupations_highlighted(r=%d,k=%d).png", r, k)),
    p_occ_dist_high_highlighted,
    width = 16,
    height = 6,
    bg = "white"
  )

  write.csv(
    occupation_dist_all_df %>%
      mutate(
        rating_group = as.character(rating_group),
        occupation = as.character(occupation)
      ),
    file.path(plot_folder, sprintf("occupation_distribution_high_vs_low_all_occupations(r=%d,k=%d).csv", r, k)),
    row.names = FALSE
  )

  grouped_occupation_breakdown_df <- user_df %>%
    filter(occupation %in% rare_occupations) %>%
    group_by(occupation) %>%
    summarise(
      overall_count = n(),
      overall_proportion = n() / nrow(user_df),
      low_rating_count = sum(low_rating_group, na.rm = TRUE),
      low_rating_proportion = ifelse(nrow(low_rating_user_df) > 0, low_rating_count / nrow(low_rating_user_df), NA_real_),
      high_rating_count = sum(high_rating_group, na.rm = TRUE),
      high_rating_proportion = ifelse(nrow(high_rating_user_df) > 0, high_rating_count / nrow(high_rating_user_df), NA_real_),
      .groups = "drop"
    ) %>%
    arrange(desc(overall_count), occupation) %>%
    mutate(grouped_bucket = grouped_occupation_label)

  write.csv(
    grouped_occupation_breakdown_df,
    file.path(plot_folder, sprintf("grouped_occupations_breakdown_high_vs_low(r=%d,k=%d).csv", r, k)),
    row.names = FALSE
  )
  
  movie_pc_df <- as.data.frame(movie_scores[, 1:min(2, ncol(movie_scores)), drop = FALSE])
  if (ncol(movie_pc_df) == 1) {
    movie_pc_df$V2 <- 0
  }
  colnames(movie_pc_df)[1:2] <- c("PC1", "PC2")
  movie_pc_df$movie_id <- as.integer(colnames(rating_matrix_ref))
  
  movie_df <- movie_pc_df
  movie_df$high_rating_fraction <- colMeans(completed_matrix >= 4)
  movie_df$low_rating_fraction <- colMeans(completed_matrix <= 2)
  movie_df$rating_sd <- apply(completed_matrix, 2, sd)
  
  genre_info <- item_info %>%
    select(movie_id, Action:Western)
  top_genres <- genre_info %>%
    summarise(across(Action:Western, sum)) %>%
    pivot_longer(everything(), names_to = "genre", values_to = "count") %>%
    arrange(desc(count)) %>%
    slice(1:5) %>%
    pull(genre)
  genre_info$true_genres <- apply(genre_info[, -1], 1, function(row) {
    active_genres <- names(row)[which(row == 1)]
    if (length(active_genres) == 0) return(NA)
    paste(active_genres, collapse = ", ")
  })
  genre_info$highlight_genre <- apply(genre_info[, -c(1, ncol(genre_info))], 1, function(row) {
    active_genres <- names(row)[which(row == 1)]
    matched <- active_genres[active_genres %in% top_genres]
    if (length(matched) > 0) matched[1] else "Other"
  })
  movie_df <- left_join(movie_df, genre_info[, c("movie_id", "highlight_genre", "true_genres")], by = "movie_id")
  movie_df$distance <- sqrt(movie_df$PC1^2 + movie_df$PC2^2)
  
  movie_top_outliers <- movie_df %>% arrange(desc(distance)) %>% slice_head(n = 30)
  movie_top_outliers <- left_join(movie_top_outliers, item_info[, c("movie_id", "title")], by = "movie_id")
  movie_top_outliers <- prepare_movie_outliers(movie_top_outliers, score_col = "distance", plot_label_n = 10)
  movie_labels_for_plot <- movie_top_outliers %>% filter(label_on_plot)
  
  write.csv(
    movie_top_outliers[, c("movie_id", "title", "true_genres", "PC1", "PC2", "distance", "high_rating_fraction", "low_rating_fraction", "rating_sd")],
    file.path(plot_folder, "movie_preference_outliers_top30.csv"),
    row.names = FALSE
  )
  
  movie_base_theme <- theme_minimal(base_size = 12) +
    theme(
      panel.grid.minor = element_blank(),
      legend.position = "right",
      plot.title = element_text(face = "bold"),
      plot.background = element_rect(fill = "white", color = NA)
    )

  movie_high_rating_threshold <- as.numeric(quantile(movie_df$high_rating_fraction, 0.8, na.rm = TRUE))
  movie_low_rating_threshold <- as.numeric(quantile(movie_df$low_rating_fraction, 0.8, na.rm = TRUE))
  movie_df$high_rating_group <- movie_df$high_rating_fraction >= movie_high_rating_threshold
  movie_df$low_rating_group <- movie_df$low_rating_fraction >= movie_low_rating_threshold
  high_rating_movie_df <- movie_df %>% filter(high_rating_group)
  low_rating_movie_df <- movie_df %>% filter(low_rating_group)

  p_movie_main_slide <- ggplot(movie_df, aes(x = PC1, y = PC2)) +
    geom_point(color = "#d9d9d9", size = 1.6, alpha = 0.45) +
    geom_point(
      data = low_rating_movie_df,
      inherit.aes = FALSE,
      aes(x = PC1, y = PC2, color = "Low-rating movies (rating 1-2)"),
      size = 2.4,
      alpha = 0.96
    ) +
    geom_point(
      data = high_rating_movie_df,
      inherit.aes = FALSE,
      aes(x = PC1, y = PC2, color = "High-rating movies (rating 4-5)"),
      size = 2.4,
      alpha = 0.98
    ) +
    scale_color_manual(
      values = c(
        "High-rating movies (rating 4-5)" = "#1f4e79",
        "Low-rating movies (rating 1-2)" = "#7fb3d5"
      ),
      breaks = c("High-rating movies (rating 4-5)", "Low-rating movies (rating 1-2)"),
      name = NULL
    ) +
    labs(
      title = "High- and Low-Rating Movies in Feature Space",
      x = "PC1", y = "PC2"
    ) +
    movie_base_theme +
    theme(
      legend.position = "top",
      legend.justification = "center",
      legend.direction = "horizontal",
      legend.box.just = "center",
      legend.background = element_rect(fill = "transparent", color = NA),
      legend.key = element_rect(fill = "transparent", color = NA),
      panel.grid.major = element_blank(),
      panel.grid.minor = element_blank(),
      plot.title = element_text(face = "bold", hjust = 0.5),
      axis.title = element_text(color = "black"),
      axis.text = element_text(color = "black"),
      axis.line = element_line(color = "#4d4d4d", linewidth = 0.5),
      axis.ticks = element_line(color = "#4d4d4d")
    ) +
    guides(color = guide_legend(nrow = 1, byrow = TRUE, override.aes = list(size = 3, alpha = 1)))
  ggsave(
    file.path(plot_folder, sprintf("PCA_MovieMatrix_HighLow_MainSlide(r=%d,k=%d).png", r, k)),
    p_movie_main_slide,
    width = 9,
    height = 6.5,
    bg = "white"
  )

  genre_columns <- setdiff(colnames(genre_info), c("movie_id", "true_genres", "highlight_genre"))
  movie_primary_genre_df <- genre_info %>%
    rowwise() %>%
    mutate(
      primary_genre = {
        active_genres <- genre_columns[which(c_across(all_of(genre_columns)) == 1)]
        if (length(active_genres) == 0) "Unknown" else active_genres[1]
      }
    ) %>%
    ungroup() %>%
    select(movie_id, primary_genre)

  movie_genre_df <- movie_df %>%
    left_join(movie_primary_genre_df, by = "movie_id") %>%
    mutate(primary_genre = ifelse(is.na(primary_genre) | primary_genre == "", "Unknown", primary_genre))

  genre_dist_low_df <- movie_genre_df %>%
    filter(low_rating_group) %>%
    count(primary_genre, name = "count") %>%
    filter(count > 0) %>%
    arrange(desc(count), primary_genre)
  low_top5_genres <- as.character(genre_dist_low_df$primary_genre[1:min(5, nrow(genre_dist_low_df))])
  genre_dist_low_df <- genre_dist_low_df %>%
    mutate(top5_flag = ifelse(primary_genre %in% low_top5_genres, "Top 5 in low-rating movies", "Other genres"))
  genre_dist_low_df$primary_genre <- factor(genre_dist_low_df$primary_genre, levels = rev(genre_dist_low_df$primary_genre))

  p_genre_dist_low <- ggplot(genre_dist_low_df, aes(x = count, y = primary_genre, alpha = top5_flag)) +
    geom_col(width = 0.72, fill = "#7fb3d5") +
    scale_alpha_manual(values = c("Top 5 in low-rating movies" = 1.0, "Other genres" = 0.25), guide = "none") +
    scale_y_discrete(labels = function(x) label_bold_top(x, low_top5_genres)) +
    labs(
      title = "Low-rating Movie Genre Distribution",
      x = "Count",
      y = NULL
    ) +
    theme_minimal(base_size = 13) +
    theme(
      panel.grid.minor = element_blank(),
      panel.grid.major.y = element_blank(),
      panel.grid.major.x = element_blank(),
      plot.title = element_text(face = "bold", hjust = 0.5),
      plot.background = element_rect(fill = "white", color = NA),
      axis.text.y = element_text(size = 17),
      axis.title.x = element_blank(),
      axis.text.x = element_blank(),
      axis.ticks.x = element_blank()
    )
  ggsave(
    file.path(plot_folder, sprintf("Genre_Distribution_Low_AllGenres_highlighted(r=%d,k=%d).png", r, k)),
    p_genre_dist_low,
    width = 16,
    height = 6,
    bg = "white"
  )

  genre_dist_high_df <- movie_genre_df %>%
    filter(high_rating_group) %>%
    count(primary_genre, name = "count") %>%
    filter(count > 0) %>%
    arrange(desc(count), primary_genre)
  high_top5_genres <- as.character(genre_dist_high_df$primary_genre[1:min(5, nrow(genre_dist_high_df))])
  genre_dist_high_df <- genre_dist_high_df %>%
    mutate(top5_flag = ifelse(primary_genre %in% high_top5_genres, "Top 5 in high-rating movies", "Other genres"))
  genre_dist_high_df$primary_genre <- factor(genre_dist_high_df$primary_genre, levels = rev(genre_dist_high_df$primary_genre))

  p_genre_dist_high <- ggplot(genre_dist_high_df, aes(x = count, y = primary_genre, alpha = top5_flag)) +
    geom_col(width = 0.72, fill = "#1f4e79") +
    scale_alpha_manual(values = c("Top 5 in high-rating movies" = 1.0, "Other genres" = 0.25), guide = "none") +
    scale_y_discrete(labels = function(x) label_bold_top(x, high_top5_genres)) +
    labs(
      title = "High-rating Movie Genre Distribution",
      x = "Count",
      y = NULL
    ) +
    theme_minimal(base_size = 13) +
    theme(
      panel.grid.minor = element_blank(),
      panel.grid.major.y = element_blank(),
      panel.grid.major.x = element_blank(),
      plot.title = element_text(face = "bold", hjust = 0.5),
      plot.background = element_rect(fill = "white", color = NA),
      axis.text.y = element_text(size = 17),
      axis.title.x = element_blank(),
      axis.text.x = element_blank(),
      axis.ticks.x = element_blank()
    )
  ggsave(
    file.path(plot_folder, sprintf("Genre_Distribution_High_AllGenres_highlighted(r=%d,k=%d).png", r, k)),
    p_genre_dist_high,
    width = 16,
    height = 6,
    bg = "white"
  )
  
  p_movie_high_frac <- ggplot(movie_df, aes(x = PC1, y = PC2, color = high_rating_fraction)) +
    geom_point(size = 1.9, alpha = 0.9) +
    scale_color_gradient(low = "#f7fcf5", high = "#005a32") +
    labs(
      title = sprintf("Movie Preference Space (Recovered Matrix): High-Rating Tendency (r=%d,k=%d)", r, k),
      subtitle = "Recovered matrix based; color = fraction of recovered scores >= 4",
      x = "PC1", y = "PC2", color = "High Rating Fraction"
    ) +
    movie_base_theme
  ggsave(file.path(plot_folder, sprintf("PCA_MovieMatrix_HighRatingFraction(r=%d,k=%d).png", r, k)), p_movie_high_frac, width = 9, height = 6.5, bg = "white")
  
  p_movie_low_frac <- ggplot(movie_df, aes(x = PC1, y = PC2, color = low_rating_fraction)) +
    geom_point(size = 1.9, alpha = 0.9) +
    scale_color_gradient(low = "#f7fbff", high = "#08306b") +
    labs(
      title = sprintf("Movie Preference Space (Recovered Matrix): Low-Rating Tendency (r=%d,k=%d)", r, k),
      subtitle = "Recovered matrix based; color = fraction of recovered scores <= 2",
      x = "PC1", y = "PC2", color = "Low Rating Fraction"
    ) +
    movie_base_theme
  ggsave(file.path(plot_folder, sprintf("PCA_MovieMatrix_LowRatingFraction(r=%d,k=%d).png", r, k)), p_movie_low_frac, width = 9, height = 6.5, bg = "white")
  
  p_movie_sd <- ggplot(movie_df, aes(x = PC1, y = PC2, color = rating_sd)) +
    geom_point(size = 1.9, alpha = 0.9) +
    scale_color_gradient(low = "#1a9850", high = "#d73027") +
    labs(
      title = sprintf("Movie PCA from Recovered Matrix: Rating SD (r=%d,k=%d)", r, k),
      subtitle = "Recovered matrix based; color = movie recovered rating standard deviation",
      x = "PC1", y = "PC2", color = "Rating SD"
    ) +
    movie_base_theme
  ggsave(file.path(plot_folder, sprintf("PCA_MovieMatrix_RatingSD(r=%d,k=%d).png", r, k)), p_movie_sd, width = 9, height = 6.5, bg = "white")
  
  p_movie_genre <- ggplot(movie_df, aes(x = PC1, y = PC2, color = highlight_genre)) +
    geom_point(size = 1.8, alpha = 0.85) +
    geom_point(
      data = movie_top_outliers,
      inherit.aes = FALSE,
      aes(x = PC1, y = PC2),
      shape = 21, fill = NA, color = "black", stroke = 0.55, size = 2.5
    ) +
    geom_label_repel(
      data = movie_labels_for_plot,
      inherit.aes = FALSE,
      aes(x = PC1, y = PC2, label = plot_label),
      size = 2.8,
      fill = "white",
      label.size = 0.2,
      box.padding = 0.5,
      point.padding = 0.25,
      min.segment.length = 0,
      max.overlaps = Inf,
      seed = 123
    ) +
    scale_color_brewer(palette = "Set2") +
    labs(
      title = sprintf("Movie Preference Space (Recovered Matrix): Genre (r=%d,k=%d)", r, k),
      subtitle = "Recovered matrix based; color = top genres + Other; black circles = preference outliers",
      x = "PC1", y = "PC2", color = "Genre"
    ) +
    coord_cartesian(clip = "off") +
    movie_base_theme +
    theme(plot.margin = margin(5.5, 30, 5.5, 5.5))
  save_movie_plot_with_panel(
    p_movie_genre,
    movie_top_outliers,
    file.path(plot_folder, sprintf("PCA_MovieMatrix_Genre_Annotated(r=%d,k=%d).png", r, k)),
    panel_title = "Preference Outliers (top 30)"
  )
  
  ################################################################
  ######### P_appro Matrix PCA & Outliers Detection ##############
  ################################################################
  
  # PCA on the P_appro matrix (rows = users)
  # No centering needed - we want to see the actual low-rank structure
  svd_P <- svd(P_appro)
  pca_P_appro_users <- svd_P$u %*% diag(sqrt(svd_P$d))
  pca_P_appro_movies <- svd_P$v %*% diag(sqrt(svd_P$d))
  
  # Apply Varimax rotation for k > 1 cases to align with natural directions
  if (k > 1) {
    # Varimax rotation for users (using first k dimensions)
    user_rotation <- varimax(pca_P_appro_users[, 1:k])
    pca_P_appro_users_rotated <- user_rotation$loadings
    
    # Varimax rotation for movies (using first k dimensions)  
    movie_rotation <- varimax(pca_P_appro_movies[, 1:k])
    pca_P_appro_movies_rotated <- movie_rotation$loadings
    
    # Replace original with rotated for k > 1 visualizations
    pca_P_appro_users[, 1:k] <- pca_P_appro_users_rotated
    pca_P_appro_movies[, 1:k] <- pca_P_appro_movies_rotated
  }
  
  # For k=1 cases
  if (k == 1) {
    user_pc1 <- as.numeric(pca_P_appro_users[, 1])
    user_df_P <- data.frame(user_id = as.integer(rownames(rating_matrix_ref)), PC1 = user_pc1)
    
    # Mark completed matrix outliers in P matrix space (not finding new outliers!)
    if (!is.null(user_top_outliers) && nrow(user_top_outliers) > 0) {
      user_df_P$is_outlier <- ifelse(user_df_P$user_id %in% user_top_outliers$user_id, "Completed_Matrix_Outlier", "Normal")
      outliers_in_P_space <- user_df_P %>% filter(is_outlier == "Completed_Matrix_Outlier")
    } else {
      user_df_P$is_outlier <- "Normal"
      outliers_in_P_space <- data.frame()
    }
    
    # Create histogram showing completed matrix outliers in P matrix space
    p <- ggplot(user_df_P, aes(x = PC1)) +
      geom_histogram(bins = 30, fill = "skyblue", color = "black") +
      labs(title = "User PC1 Distribution in P Matrix Space (k = 1)",
           subtitle = "Red points = Outliers from Completed Matrix",
           x = "PC1 (P Matrix Space)", y = "Count") +
      theme_minimal()
    
    if (nrow(outliers_in_P_space) > 0) {
      p <- p + 
        geom_rug(data = outliers_in_P_space, aes(x = PC1), color = "red", size = 1) +
        geom_text_repel(data = outliers_in_P_space, 
                        aes(x = PC1, y = 0, label = user_id), 
                        color = "red", size = 2.5, 
                        nudge_y = max(hist(user_pc1, plot = FALSE)$counts) * 0.1)
    }
    
    ggsave(file.path(plot_folder, sprintf("P_User_PC1_Histogram(r=%d,k=1).png", r)), p, width = 8, height = 6)
    
    movie_pc1 <- as.numeric(pca_P_appro_movies[, 1])
    movie_df_P <- data.frame(movie_id = as.integer(colnames(rating_matrix_ref)), PC1 = movie_pc1)
    
    # Mark completed matrix outliers in P matrix space (not finding new outliers!)
    if (!is.null(movie_top_outliers) && nrow(movie_top_outliers) > 0) {
      movie_df_P$is_outlier <- ifelse(movie_df_P$movie_id %in% movie_top_outliers$movie_id, "Completed_Matrix_Outlier", "Normal")
      movie_outliers_in_P_space <- movie_df_P %>% filter(is_outlier == "Completed_Matrix_Outlier")
      
      # Add movie titles for outliers with stable row alignment
      movie_outliers_in_P_space <- left_join(
        movie_outliers_in_P_space,
        movie_top_outliers[, c("movie_id", "outlier_rank", "plot_label", "panel_label", "label_on_plot")],
        by = "movie_id"
      )
    } else {
      movie_df_P$is_outlier <- "Normal"
      movie_outliers_in_P_space <- data.frame()
    }
    
    # Create histogram showing completed matrix outliers in P matrix space
    p_movie <- ggplot(movie_df_P, aes(x = PC1)) +
      geom_histogram(bins = 30, fill = "orange", color = "black") +
      labs(title = "Movie PC1 Distribution in P Matrix Space (k = 1)",
           subtitle = "Red points = Outliers from Completed Matrix",
           x = "PC1 (P Matrix Space)", y = "Count") +
      theme_minimal()
    
    if (nrow(movie_outliers_in_P_space) > 0) {
      movie_outliers_in_P_space <- movie_outliers_in_P_space %>% arrange(outlier_rank)
      movie_labels_for_plot <- movie_outliers_in_P_space %>% filter(label_on_plot)
      movie_labels_for_plot$label_y <- max(hist(movie_pc1, plot = FALSE)$counts) * 0.55

      p_movie <- p_movie + 
        geom_rug(data = movie_outliers_in_P_space, aes(x = PC1), color = "red", size = 1) +
        geom_label_repel(
          data = movie_labels_for_plot,
          aes(x = PC1, y = label_y, label = plot_label),
          color = "red",
          fill = "white",
          size = 2.7,
          label.size = 0.2,
          box.padding = 0.45,
          point.padding = 0.2,
          min.segment.length = 0,
          max.overlaps = Inf,
          seed = 123
        )
    }
    
    p_movie <- p_movie +
      coord_cartesian(clip = "off") +
      theme(plot.margin = margin(5.5, 30, 5.5, 5.5))

    save_movie_plot_with_panel(
      p_movie,
      movie_outliers_in_P_space %>% arrange(outlier_rank),
      file.path(plot_folder, sprintf("P_Movie_PC1_Histogram(r=%d,k=1).png", r)),
      panel_title = "Completed-Matrix Outliers",
      height = 8.5
    )
    
  } else {
    # Current PCA scatter plots for k > 1
  
  pca_P_appro_user_df <- as.data.frame(pca_P_appro_users[, 1:2])
  colnames(pca_P_appro_user_df) <- c("PC1", "PC2")
  pca_P_appro_user_df$user_id <- as.integer(rownames(rating_matrix_ref))
  
  
  # Label user outliers - check if user_top_outliers exists and is not NULL
  if (!is.null(user_top_outliers) && nrow(user_top_outliers) > 0) {
    pca_P_appro_user_df$is_user_outlier <- ifelse(
      pca_P_appro_user_df$user_id %in% user_top_outliers$user_id, "Preference_Outlier", "Normal"
    )
  } else {
    pca_P_appro_user_df$is_user_outlier <- "Normal"
  }
  pca_P_appro_user_df <- left_join(
    pca_P_appro_user_df,
    user_df[, c("user_id", "high_rating_fraction", "low_rating_fraction", "rating_sd", "distance")],
    by = "user_id"
  )
  pca_P_appro_user_hl_df <- pca_P_appro_user_df %>%
    left_join(
      user_df[, c("user_id", "high_rating_group", "low_rating_group")],
      by = "user_id"
    )
  high_rating_user_in_missingness <- pca_P_appro_user_hl_df %>% filter(high_rating_group)
  low_rating_user_in_missingness <- pca_P_appro_user_hl_df %>% filter(low_rating_group)

  p_user_missingness_main <- ggplot(pca_P_appro_user_hl_df, aes(x = PC1, y = PC2)) +
    geom_point(color = "#d9d9d9", size = 1.6, alpha = 0.45) +
    geom_point(
      data = low_rating_user_in_missingness,
      inherit.aes = FALSE,
      aes(x = PC1, y = PC2, color = "Low-rating users (rating 1-2)"),
      size = 2.4,
      alpha = 0.96
    ) +
    geom_point(
      data = high_rating_user_in_missingness,
      inherit.aes = FALSE,
      aes(x = PC1, y = PC2, color = "High-rating users (rating 4-5)"),
      size = 2.4,
      alpha = 0.98
    ) +
    scale_color_manual(
      values = c(
        "High-rating users (rating 4-5)" = "#2f6f4f",
        "Low-rating users (rating 1-2)" = "#a8d5a2"
      ),
      breaks = c("High-rating users (rating 4-5)", "Low-rating users (rating 1-2)"),
      name = NULL
    ) +
    labs(
      title = "High- and Low-Rating Users in Missingness Space",
      x = "PC1", y = "PC2"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      legend.position = "top",
      legend.justification = "center",
      legend.direction = "horizontal",
      legend.box.just = "center",
      legend.background = element_rect(fill = "transparent", color = NA),
      legend.key = element_rect(fill = "transparent", color = NA),
      panel.grid.major = element_blank(),
      panel.grid.minor = element_blank(),
      plot.title = element_text(face = "bold", hjust = 0.5),
      axis.title = element_text(color = "black"),
      axis.text = element_text(color = "black"),
      axis.line = element_line(color = "#4d4d4d", linewidth = 0.5),
      axis.ticks = element_line(color = "#4d4d4d")
    ) +
    guides(color = guide_legend(nrow = 1, byrow = TRUE, override.aes = list(size = 3, alpha = 1)))
  ggsave(
    file.path(plot_folder, sprintf("PCA_UserMissingness_HighLow_MainSlide(r=%d,k=%d).png", r, k)),
    p_user_missingness_main,
    width = 9,
    height = 6.5,
    bg = "white"
  )
  user_outlier_labels <- pca_P_appro_user_df %>%
    filter(is_user_outlier == "Preference_Outlier") %>%
    arrange(desc(distance)) %>%
    slice_head(n = 10)
  
  # Plot user PCA with outliers
  p_user_missing <- ggplot(pca_P_appro_user_df, aes(x = PC1, y = PC2, color = is_user_outlier)) +
    geom_point(size = 1.9) +
    geom_text_repel(
      data = user_outlier_labels,
      aes(label = user_id),
      size = 2.8,
      box.padding = 0.35,
      point.padding = 0.25,
      min.segment.length = 0,
      max.overlaps = Inf,
      seed = 123
    ) +
    scale_color_manual(values = c("Preference_Outlier" = "red", "Normal" = "blue")) +
    labs(
      title = "PCA of Estimated Missingness Matrix P_appro (User Space)",
      subtitle = "PCA is applied to estimated missingness matrix P_appro; red points are preference outliers from recovered matrix (not re-detected in P space)",
      x = "PC1", y = "PC2", color = "User Type"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      panel.grid.minor = element_blank(),
      legend.position = "right",
      plot.title = element_text(face = "bold"),
      plot.background = element_rect(fill = "white", color = NA)
    )
  
  ggsave(file.path(plot_folder, sprintf("P_Heterogeneous_User_Outliers(r=%d,k=%d).png", r, k)), p_user_missing, width = 9, height = 6.5, bg = "white")
  
  p_user_missing_high <- ggplot(pca_P_appro_user_df, aes(x = PC1, y = PC2, color = high_rating_fraction)) +
    geom_point(size = 1.9, alpha = 0.9) +
    geom_point(
      data = pca_P_appro_user_df %>% filter(is_user_outlier == "Preference_Outlier"),
      inherit.aes = FALSE,
      aes(x = PC1, y = PC2),
      shape = 21, fill = NA, color = "red", stroke = 0.7, size = 2.5
    ) +
    scale_color_gradient(low = "#f7fcf5", high = "#005a32") +
    labs(
      title = "P_appro User PCA with Preference Outliers and High-Rating Tendency",
      subtitle = "PCA on estimated missingness matrix P_appro; red circles are recovered-matrix preference outliers; color = user high-rating fraction (>=4)",
      x = "PC1", y = "PC2", color = "High Rating Fraction"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      panel.grid.minor = element_blank(),
      legend.position = "right",
      plot.title = element_text(face = "bold"),
      plot.background = element_rect(fill = "white", color = NA)
    )
  ggsave(
    file.path(plot_folder, sprintf("P_Heterogeneous_User_PreferenceOutliers_WithHighRatingFraction(r=%d,k=%d).png", r, k)),
    p_user_missing_high,
    width = 9,
    height = 6.5,
    bg = "white"
  )
  
  
  
  # PCA on the P_appro matrix (rows = movies)
  pca_P_appro_movie_df <- as.data.frame(pca_P_appro_movies[, 1:2])
  colnames(pca_P_appro_movie_df) <- c("PC1", "PC2")
  pca_P_appro_movie_df$movie_id <- as.integer(colnames(rating_matrix_ref))
  
  # Label movie outliers - check if movie_top_outliers exists and is not NULL
  if (!is.null(movie_top_outliers) && nrow(movie_top_outliers) > 0) {
    pca_P_appro_movie_df$is_movie_outlier <- ifelse(
      pca_P_appro_movie_df$movie_id %in% movie_top_outliers$movie_id, "Movie_Outlier", "Normal"
    )
  } else {
    pca_P_appro_movie_df$is_movie_outlier <- "Normal"
  }
  
  # Merge movie titles
  pca_P_appro_movie_df <- left_join(
    pca_P_appro_movie_df,
    item_info[, c("movie_id", "title")],
    by = "movie_id"
  )
  pca_P_appro_movie_df <- left_join(
    pca_P_appro_movie_df,
    movie_top_outliers[, c("movie_id", "outlier_rank", "plot_label", "panel_label", "label_on_plot")],
    by = "movie_id"
  )

  # High/low-rating movies in missingness space (P_appro movie-side PCA)
  pca_P_appro_movie_hl_df <- pca_P_appro_movie_df %>%
    left_join(
      movie_df[, c("movie_id", "high_rating_group", "low_rating_group", "high_rating_fraction", "low_rating_fraction")],
      by = "movie_id"
    )

  movie_missingness_colored_points_df <- pca_P_appro_movie_hl_df %>%
    mutate(
      color_group = case_when(
        high_rating_group ~ "High-rating movies (rating 4-5)",
        !high_rating_group & low_rating_group ~ "Low-rating movies (rating 1-2)",
        TRUE ~ "Other movies"
      )
    ) %>%
    filter(color_group != "Other movies") %>%
    transmute(
      movie_id = movie_id,
      title = title,
      color_group = color_group,
      high_rating_group = high_rating_group,
      low_rating_group = low_rating_group,
      high_rating_fraction = high_rating_fraction,
      low_rating_fraction = low_rating_fraction,
      PC1_missingness = PC1,
      PC2_missingness = PC2
    ) %>%
    arrange(color_group, desc(high_rating_fraction), movie_id)

  write.csv(
    movie_missingness_colored_points_df,
    file.path(plot_folder, sprintf("movie_colored_points_missingness_space(r=%d,k=%d).csv", r, k)),
    row.names = FALSE
  )
  high_rating_movie_in_missingness <- pca_P_appro_movie_hl_df %>% filter(high_rating_group)
  low_rating_movie_in_missingness <- pca_P_appro_movie_hl_df %>% filter(low_rating_group)

  p_movie_missingness_main <- ggplot(pca_P_appro_movie_hl_df, aes(x = PC1, y = PC2)) +
    geom_point(color = "#d9d9d9", size = 1.6, alpha = 0.45) +
    geom_point(
      data = low_rating_movie_in_missingness,
      inherit.aes = FALSE,
      aes(x = PC1, y = PC2, color = "Low-rating movies (rating 1-2)"),
      size = 2.4,
      alpha = 0.96
    ) +
    geom_point(
      data = high_rating_movie_in_missingness,
      inherit.aes = FALSE,
      aes(x = PC1, y = PC2, color = "High-rating movies (rating 4-5)"),
      size = 2.4,
      alpha = 0.98
    ) +
    scale_color_manual(
      values = c(
        "High-rating movies (rating 4-5)" = "#2f6f4f",
        "Low-rating movies (rating 1-2)" = "#a8d5a2"
      ),
      breaks = c("High-rating movies (rating 4-5)", "Low-rating movies (rating 1-2)"),
      name = NULL
    ) +
    labs(
      title = "High- and Low-Rating Movies in Missingness Space",
      x = "PC1", y = "PC2"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      legend.position = "top",
      legend.justification = "center",
      legend.direction = "horizontal",
      legend.box.just = "center",
      legend.background = element_rect(fill = "transparent", color = NA),
      legend.key = element_rect(fill = "transparent", color = NA),
      panel.grid.major = element_blank(),
      panel.grid.minor = element_blank(),
      plot.title = element_text(face = "bold", hjust = 0.5),
      axis.title = element_text(color = "black"),
      axis.text = element_text(color = "black"),
      axis.line = element_line(color = "#4d4d4d", linewidth = 0.5),
      axis.ticks = element_line(color = "#4d4d4d")
    ) +
    guides(color = guide_legend(nrow = 1, byrow = TRUE, override.aes = list(size = 3, alpha = 1)))
  ggsave(
    file.path(plot_folder, sprintf("PCA_MovieMissingness_HighLow_MainSlide(r=%d,k=%d).png", r, k)),
    p_movie_missingness_main,
    width = 9,
    height = 6.5,
    bg = "white"
  )
  
  # Plot movie PCA with outliers
  p_movie <- ggplot(pca_P_appro_movie_df, aes(x = PC1, y = PC2, color = is_movie_outlier)) +
    geom_point(size = 1.9) +
    geom_label_repel(
      data = pca_P_appro_movie_df %>% filter(is_movie_outlier == "Movie_Outlier", label_on_plot),
      aes(label = plot_label),
      size = 2.8,
      fill = "white",
      label.size = 0.2,
      box.padding = 0.5,
      point.padding = 0.25,
      min.segment.length = 0,
      max.overlaps = Inf,
      seed = 123
    ) +
    scale_color_manual(values = c("Movie_Outlier" = "red", "Normal" = "blue")) +
    labs(
      title = "PCA of P_appro Matrix (Movie Missingness Patterns)",
      subtitle = if(k > 1) {
        "Varimax rotated components; top 10 outliers are labeled in-plot and full list is shown at right"
      } else {
        "Top 10 outliers are labeled in-plot and full list is shown at right"
      },
      x = "PC1", y = "PC2", color = "Movie Type"
    ) +
    coord_cartesian(clip = "off") +
    theme_minimal() +
    theme(plot.margin = margin(5.5, 30, 5.5, 5.5))
  
  save_movie_plot_with_panel(
    p_movie,
    pca_P_appro_movie_df %>% filter(is_movie_outlier == "Movie_Outlier") %>% arrange(outlier_rank),
    file.path(plot_folder, sprintf("P_Heterogeneous_Movie_Outliers(r=%d,k=%d).png", r, k)),
    panel_title = "Completed-Matrix Outliers",
    height = 8.5
  )
  
  organize_plot_folder(plot_folder)
  }
}
