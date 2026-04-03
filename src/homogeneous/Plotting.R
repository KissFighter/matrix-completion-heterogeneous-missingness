########### Homogeneous ##########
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

all_dirs <- list.dirs(
  path = file.path(repo_root, "results", "ml100k", "homogeneous"),
  recursive = FALSE,
  full.names = TRUE
)
homo_dirs <- all_dirs[grepl("^data_homo\\(r=\\d+\\)$", basename(all_dirs))]

for (folder in homo_dirs) {
  message("Processing folder: ", folder)
  
  matches <- str_match(folder, "data_homo\\(r=(\\d+)\\)")
  r <- as.integer(matches[2])
  
  rdata_path <- file.path(folder, "GD_homo.RData")
  if (!file.exists(rdata_path)) {
    warning("Missing GD_homo.RData in ", folder)
    next
  }
  load(rdata_path)
  
  plot_folder <- file.path(
    repo_root,
    "results",
    "ml100k",
    "figures",
    sprintf("plots_homo(r=%d)", r)
  )
  if (!dir.exists(plot_folder)) dir.create(plot_folder, recursive = TRUE)

  # downlaod the graphs
  png(file.path(plot_folder,sprintf("loss_history_homo(r=%d).png", r)))
  plot(GD_homo$loss_history, type = "l", col = "blue", 
       xlab = "Iteration", ylab = "Loss", 
       main = "Loss", log = "y", lwd = 2)
  abline(h = 0, col = "red", lty = 2)
  grid()
  dev.off()
  png(file.path(plot_folder,sprintf("grad_X_norms_homo(r=%d).png", r)))
  plot(GD_homo$grad_X_norms, type = "l", col = "darkgreen", 
       xlab = "Iteration", ylab = "||grad_X||_F", 
       main = "Gradient of X (F norm)", log = "y", lwd = 2)
  grid()
  dev.off()
  png(file.path(plot_folder,sprintf("grad_Y_norms_homo(r=%d).png", r)))
  plot(GD_homo$grad_Y_norms, type = "l", col = "purple", 
       xlab = "Iteration", ylab = "||grad_Y||_F", 
       main = "Gradient of Y (F norm)", log = "y", lwd = 2)
  grid()
  dev.off()
  png(file.path(plot_folder,sprintf("gradient_norms_homo(r=%d).png", r)))
  plot(GD_homo$grad_X_norms, type = "l", col = "darkgreen", 
       xlab = "Iteration", ylab = "Gradient Norm", 
       main = "Gradient Norms Over Iterations", 
       log = "y", lwd = 2, ylim = range(c(GD_homo$grad_X_norms, GD_homo$grad_Y_norms)))
  lines(GD_homo$grad_Y_norms, col = "purple", lwd = 2)
  legend("topright", legend = c("||grad_X||_F", "||grad_Y||_F"), 
         col = c("darkgreen", "purple"), lty = 1, lwd = 2)
  grid()
  dev.off()


  # PCA on the P_hat_matrix matrix
  pca_P_hat_matrix <- prcomp(P_hat_matrix)
  # Extract the first two principal components
  pca_P_hat_matrix_df <- as.data.frame(pca_P_hat_matrix$x[, 1:2])
  # visualize the PCA results
  ggplot(pca_P_hat_matrix_df, aes(x = PC1, y = PC2)) +
    geom_point(size = 2, color = "blue") +
    labs(title = "PCA of P_appro Matrix",
         x = "PC1", y = "PC2") +
    theme_minimal()
  # save the plot
  ggsave(file.path(plot_folder,"P_Homogeneous.png"), width = 8, height = 6)
  
  
  ################################################################
  
  completed_matrix <- GD_homo$X %*% t(GD_homo$Y)
  # No centering needed - data is intrinsically low rank
  svd_result <- svd(completed_matrix)
  
  user_scores <- svd_result$u %*% diag(sqrt(svd_result$d))
  movie_scores <- svd_result$v %*% diag(sqrt(svd_result$d))


  ################################################################
  
  ##################################
  ############################
  ## User PCA & Outliers
  ############################
  if (r == 1) {
    # For r=1: 1D histogram for completed matrix
    user_pc1 <- as.numeric(user_scores[, 1])
    user_df <- data.frame(user_id = as.integer(rownames(rating_matrix_dense)), PC1 = user_pc1)
    user_df <- left_join(user_df, user_info[, c("user_id", "occupation", "age", "gender", "zip_code")], by = "user_id")
    
    # 1D outlier detection (extreme PC1 values)
    user_top_outliers <- user_df %>% 
      arrange(desc(abs(PC1))) %>% 
      slice(1:25)
    
    ggplot(user_df, aes(x = PC1)) +
      geom_histogram(bins = 30, fill = "lightgreen", color = "black") +
      geom_rug(data = user_top_outliers, aes(x = PC1), color = "red", size = 1) +
      geom_text_repel(data = user_top_outliers, 
                      aes(x = PC1, y = 0, label = user_id), 
                      color = "red", size = 2.5, 
                      nudge_y = max(hist(user_pc1, plot = FALSE)$counts) * 0.1) +
      labs(title = "User PC1 Distribution with Outliers (r = 1)",
           x = "PC1", y = "Count") +
      theme_minimal()
    
    ggsave(file.path(plot_folder, sprintf("UserMatrix_PC1_Histogram(r=1).png")), width = 8, height = 6)
    
    write.csv(user_top_outliers[, c("user_id", "age", "gender", "occupation", "zip_code", "PC1")],
              file.path(plot_folder, sprintf("user_top25_outliers(r=%d).csv", r)), row.names = FALSE)
    
  } else {
    # For r>1: 2D scatter plot
    user_df <- as.data.frame(user_scores[, 1:2])
    colnames(user_df) <- c("PC1", "PC2")
    user_df$user_id <- as.integer(rownames(rating_matrix_dense))
    
    # Merge user info
    user_df <- left_join(user_df, user_info[, c("user_id", "occupation", "age", "gender", "zip_code")], by = "user_id")
    
    # Identify top 5 occupations
    top_occupations <- user_df %>%
      count(occupation, sort = TRUE) %>%
      slice(1:5) %>%
      pull(occupation)
    
    # Add label column (Top 5 or Else)
    user_df$highlight_occupation <- ifelse(user_df$occupation %in% top_occupations,
                                           user_df$occupation, "else")
    
    # 2D outlier detection (distance from origin)
    user_df$distance <- sqrt(user_df$PC1^2 + user_df$PC2^2)
    user_top_outliers <- user_df %>% top_n(25, distance)
    
    # Plot
    ggplot(user_df, aes(x = PC1, y = PC2, color = highlight_occupation)) +
      geom_point(size = 2) +
      geom_text_repel(data = user_top_outliers, aes(label = user_id), size = 3) +
      labs(title = "PCA of User Matrix (Top 25 Occupations)",
           x = "PC1", y = "PC2", color = "Occupation") +
      theme_minimal()
    
    ggsave(file.path(plot_folder, sprintf("PCA_UserMatrix_Top25_Occupations(r=%d).png", r)), width = 8, height = 6)
    
    write.csv(user_top_outliers[, c("user_id", "age", "gender", "occupation", "zip_code", "distance")],
              file.path(plot_folder, sprintf("user_top25_outliers(r=%d).csv", r)), row.names = FALSE)
  }
  
  
  ############################
  ## Movie PCA & Outliers
  ############################
  if (r == 1) {
    # For r=1: 1D histogram for completed matrix
    movie_pc1 <- as.numeric(movie_scores[, 1])
    movie_df <- data.frame(movie_id = as.integer(colnames(rating_matrix_dense)), PC1 = movie_pc1)
    
    # 1D outlier detection (extreme PC1 values)
    movie_top_outliers <- movie_df %>% 
      arrange(desc(abs(PC1))) %>% 
      slice(1:30)
    
    # Add movie titles with stable row alignment
    movie_top_outliers <- left_join(
      movie_top_outliers,
      item_info[, c("movie_id", "title")],
      by = "movie_id"
    )
    movie_top_outliers$abs_pc1 <- abs(movie_top_outliers$PC1)
    movie_top_outliers <- prepare_movie_outliers(movie_top_outliers, score_col = "abs_pc1", plot_label_n = 10)
    movie_labels_for_plot <- movie_top_outliers %>% filter(label_on_plot)
    label_y <- max(hist(movie_pc1, plot = FALSE)$counts) * 0.55
    movie_labels_for_plot$label_y <- label_y

    movie_plot <- ggplot(movie_df, aes(x = PC1)) +
      geom_histogram(bins = 30, fill = "lightcoral", color = "black") +
      geom_rug(data = movie_top_outliers, aes(x = PC1), color = "red", size = 1) +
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
      ) +
      labs(title = "Movie PC1 Distribution with Outliers (r = 1)",
           subtitle = "Top 10 outliers are labeled in-plot; full top 30 list is shown at right",
           x = "PC1", y = "Count") +
      coord_cartesian(clip = "off") +
      theme_minimal() +
      theme(plot.margin = margin(5.5, 30, 5.5, 5.5))
    
    save_movie_plot_with_panel(
      movie_plot,
      movie_top_outliers,
      file.path(plot_folder, sprintf("MovieMatrix_PC1_Histogram(r=1).png")),
      panel_title = "Movie Outliers (top 30)"
    )
    
    write.csv(movie_top_outliers[, c("movie_id", "title", "PC1")],
              file.path(plot_folder, sprintf("movie_top30_outliers(r=%d).csv", r)), row.names = FALSE)
    
  } else {
    # For r>1: 2D scatter plot
    movie_df <- as.data.frame(movie_scores[, 1:2])
    colnames(movie_df) <- c("PC1", "PC2")
    movie_df$movie_id <- as.integer(colnames(rating_matrix_dense))
    
    # Get top 5 genres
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
      return(paste(active_genres, collapse = ", "))
    })
    
    genre_info$highlight_genre <- apply(genre_info[, -c(1, ncol(genre_info))], 1, function(row) {
      active_genres <- names(row)[which(row == 1)]
      matched <- active_genres[active_genres %in% top_genres]
      if (length(matched) > 0) return(matched[1]) else return("Other")
    })
    
    movie_df <- left_join(movie_df, genre_info[, c("movie_id", "highlight_genre", "true_genres")], by = "movie_id")
    
    # 2D outlier detection (distance from origin)
    movie_df$distance <- sqrt(movie_df$PC1^2 + movie_df$PC2^2)
    movie_top_outliers <- movie_df %>% top_n(30, distance) 
    
    # Add movie titles with stable row alignment
    movie_top_outliers <- left_join(
      movie_top_outliers,
      item_info[, c("movie_id", "title")],
      by = "movie_id"
    )
    movie_top_outliers <- prepare_movie_outliers(movie_top_outliers, score_col = "distance", plot_label_n = 10)
    movie_labels_for_plot <- movie_top_outliers %>% filter(label_on_plot)
    
    # Plot
    movie_plot <- ggplot(movie_df, aes(x = PC1, y = PC2, color = highlight_genre)) +
      geom_point(size = 1.8, alpha = 0.85) +
      geom_point(
        data = movie_top_outliers,
        inherit.aes = FALSE,
        aes(x = PC1, y = PC2),
        shape = 21, fill = "white", color = "black", size = 2.3, stroke = 0.45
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
      labs(title = "PCA of Movie Matrix (Top 30 Genres)",
           subtitle = "Top 10 outliers are labeled in-plot; full top 30 list is shown at right",
           x = "PC1", y = "PC2", color = "Genre") +
      coord_cartesian(clip = "off") +
      theme_minimal() +
      theme(plot.margin = margin(5.5, 30, 5.5, 5.5))
    
    save_movie_plot_with_panel(
      movie_plot,
      movie_top_outliers,
      file.path(plot_folder, sprintf("PCA_MovieMatrix_Top30_Genres(r=%d).png", r)),
      panel_title = "Movie Outliers (top 30)"
    )
    
    write.csv(movie_top_outliers[, c("movie_id", "title", "true_genres", "distance")],
              file.path(plot_folder, sprintf("movie_top30_outliers(r=%d).csv", r)), row.names = FALSE)
  }

}
