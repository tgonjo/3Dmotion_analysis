
library(readr)
library(dplyr)
library(purrr)
library(stringr)
# choose.files is in utils (loaded by default); for RStudio use file.choose if needed

# ------------------------------
#  Columns to export
# ------------------------------
cols <- c(
  "Time (s)",
  "centre_of_mass X", "centre_of_mass Y", "centre_of_mass Z",
  "left_ankle X", "left_ankle Y", "left_ankle Z",
  "right_ankle X", "right_ankle Y", "right_ankle Z",
  "left_ankle_angle X", "left_ankle_angle Y", "left_ankle_angle Z",
  "left_hip_angle X", "left_hip_angle Y", "left_hip_angle Z",
  "left_knee_angle X", "left_knee_angle Y", "left_knee_angle Z",
  "pelvis_angle X", "pelvis_angle Y", "pelvis_angle Z",
  "right_ankle_angle X", "right_ankle_angle Y", "right_ankle_angle Z",
  "right_hip_angle X", "right_hip_angle Y", "right_hip_angle Z",
  "right_knee_angle X", "right_knee_angle Y", "right_knee_angle Z",
  "trunk_angle X", "trunk_angle Y", "trunk_angle Z"
)

# ------------------------------
#  Reusable processing function for ONE file
# ------------------------------
process_one <- function(in_path, cols, sf = 100, verbose = TRUE) {
  if (verbose) message("Processing: ", in_path)
  
  # Read text
  raw_data <- readr::read_tsv(in_path, show_col_types = FALSE)
  # Remove rows 2 and 3 (your header format)
  raw_data2 <- raw_data[-c(2, 3), , drop = FALSE]
  
  # Merge 1st and 2nd rows to form column names
  row1 <- as.character(raw_data2[1, , drop = TRUE])
  row2 <- as.character(raw_data2[2, , drop = TRUE])
  merged_header <- ifelse(nzchar(trimws(row2)), paste0(row1, " ", row2), row1)
  names(raw_data2) <- merged_header
  
  # Remove the two header rows
  df_inc_NA <- raw_data2[-c(1, 2), , drop = FALSE]
  
  # Helper for numeric-only rows
  is_number <- function(x) {
    if (is.numeric(x)) return(is.finite(x))
    sx <- suppressWarnings(as.numeric(as.character(x)))
    !is.na(sx) & is.finite(sx)
  }
  
  rows_all_numbers <- df_inc_NA %>%
    mutate(.row_ok = purrr::pmap_lgl(., ~ {
      vals <- list(...)
      all(purrr::map_lgl(vals, is_number))
    }))
  
  idx_all <- which(rows_all_numbers$.row_ok)
  if (length(idx_all) == 0) stop("No rows found where all columns contain numbers in: ", in_path)
  
  start_idx <- idx_all[1]
  end_idx   <- idx_all[length(idx_all)]
  df <- df_inc_NA %>% dplyr::slice(start_idx:end_idx)
  
  # Time vector from sampling frequency
  time_vec <- seq(0, by = 1/sf, length.out = nrow(df))
  
  # Add/replace time column
  if ("NA ITEM" %in% names(df)) {
    df <- df %>%
      mutate(`Time (s)` = time_vec) %>%
      select(`Time (s)`, dplyr::everything(), -`NA ITEM`)
  } else {
    df <- df %>%
      mutate(`Time (s)` = time_vec) %>%
      dplyr::relocate(`Time (s)`, .before = 1)
  }
  
  # Select requested columns; handle missing gracefully
  cols_present <- intersect(cols, names(df))
  cols_missing <- setdiff(cols, names(df))
  df_filtered <- df %>% dplyr::select(dplyr::all_of(cols_present))
  
  if (length(cols_missing) > 0 && verbose) {
    message("  Missing ", length(cols_missing), " column(s) in ", basename(in_path), ": ",
            paste(cols_missing, collapse = ", "))
  }
  
  # Return both filtered df and info
  list(
    filtered = df_filtered,
    present = cols_present,
    missing = cols_missing
  )
}

# ------------------------------
#  Batch runner: select files, process, and export
# ------------------------------
batch_process <- function(sf = 100, write_RData = FALSE, verbose = TRUE) {
  # Let user select multiple .txt files (Windows-friendly)
  paths <- choose.files(
    caption = "Select one or more .txt files to process",
    filters = c("Text files (*.txt)", "*.txt"),
    multi = TRUE
  )
  if (length(paths) == 0) {
    message("No files selected. Aborting.")
    return(invisible(NULL))
  }
  
  results <- vector("list", length(paths))
  names(results) <- basename(paths)
  
  for (i in seq_along(paths)) {
    in_path <- paths[i]
    out_dir <- dirname(in_path)
    base    <- tools::file_path_sans_ext(basename(in_path))
    
    # Process one file
    res <- tryCatch(
      process_one(in_path, cols, sf = sf, verbose = verbose),
      error = function(e) {
        message("ERROR processing ", basename(in_path), ": ", conditionMessage(e))
        return(NULL)
      }
    )
    
    if (is.null(res)) {
      results[[i]] <- NULL
      next
    }
    
    df_filtered <- res$filtered
    
    # Export CSV (.csv) and R variable file (.rds). Optional: also .RData
    csv_path  <- file.path(out_dir, paste0(base, ".csv"))
    rds_path  <- file.path(out_dir, paste0(base, ".rds"))
    rdata_path <- file.path(out_dir, paste0(base, ".RData"))
    
    # Write CSV
    readr::write_csv(df_filtered, csv_path)
    # Write RDS
    saveRDS(df_filtered, rds_path)
    # Optionally write RData with object name 'filtered_df'
    if (write_RData) {
      filtered_df <- df_filtered
      save(filtered_df, file = rdata_path)
    }
    
    if (verbose) {
      message("Saved: ", csv_path)
      message("Saved: ", rds_path)
      if (write_RData) message("Saved: ", rdata_path)
    }
    
    results[[i]] <- res
  }
  
  # Return a summary
  invisible(results)
}

# ------------------------------
#  Run batch
# ------------------------------
# Example: run with default sf=100, write both CSV and RDS (and optionally RData)
# Set write_RData = TRUE if you also want .RData in addition to .rds

batch_results <- batch_process(sf = 100, write_RData = FALSE, verbose = TRUE)



