library(dplR)
library(tidyverse)
library(writexl)
library(readxl)

# Load metadata
meta_df <- read_excel(
  "D:/SHDI-RWI(SPEI)/data/SHDI data/point_with_shdi.xlsx",
  col_types = rep("guess", 12)
) %>% 
  select(
    Collection_Name, Latitude, Longitude,
    Common_Name, Tree_Species_Code, shdi1, shdi2
  ) %>% 
  distinct(Collection_Name, .keep_all = TRUE)

# Longest contiguous valid segment inside the window, then extend backwards
longest_in_window_then_extend <- function(valid_mask, window_mask, min_len=15) {
  n <- length(valid_mask)
  best_start <- NA; best_len <- 0; current_start <- NA
  
  # 1) find all contiguous segments inside the window
  for(i in seq_len(n)) {
    if(valid_mask[i] && window_mask[i]) {
      if(is.na(current_start)) current_start <- i
    } else if(!is.na(current_start)) {
      len_seg <- i - current_start
      if(len_seg >= min_len && len_seg > best_len) {
        best_len   <- len_seg
        best_start <- current_start
      }
      current_start <- NA
    }
  }
  # check the trailing segment
  if(!is.na(current_start)) {
    len_seg <- n + 1 - current_start
    if(len_seg >= min_len && len_seg > best_len) {
      best_len   <- len_seg
      best_start <- current_start
    }
  }
  # no qualifying segment
  if(is.na(best_start)) return(rep(FALSE, n))
  
  seg_end <- best_start + best_len - 1
  
  # 2) extend backwards
  ext_start <- best_start
  if(best_start > 1) {
    for(j in (best_start-1):1) {
      if(valid_mask[j]) {
        ext_start <- j
      } else {
        break
      }
    }
  }
  
  # return mask
  mask <- rep(FALSE, n)
  mask[ext_start:seg_end] <- TRUE
  mask
}

# Core processing function
process_rwi_hybrid <- function(input_file) {
  collection_id <- tools::file_path_sans_ext(basename(input_file))
  
  # read table and clean sentinel values
  df <- read_excel(input_file) %>%
    rename(Year = 1) %>%
    mutate(
      Year = as.integer(Year),
      across(-Year, ~ ifelse(.x %in% c(999, -9999, 9999), NA, as.numeric(.x)))
    ) %>%
    arrange(Year) %>%
    distinct(Year, .keep_all = TRUE)
  
  years <- df$Year
  window_mask <- years >= 1960 & years <= 2023
  
  vals <- as.matrix(df %>% select(-Year))
  n <- nrow(vals); p <- ncol(vals)
  
  mask_mat <- matrix(FALSE, nrow=n, ncol=p)
  for(j in seq_len(p)) {
    valid_mask <- !is.na(vals[,j])
    mask_mat[,j] <- longest_in_window_then_extend(valid_mask, window_mask, min_len=15)
  }
  
  masked_vals <- vals
  masked_vals[!mask_mat] <- NA
  
  keep_row <- rowSums(!is.na(masked_vals)) >= 5
  final_vals <- masked_vals[keep_row, , drop=FALSE]
  final_years <- years[keep_row]
  
  if(length(final_years) < 15) return(NULL)
  
  # drop columns that are entirely NA
  has_data <- colSums(!is.na(final_vals)) > 0
  final_vals <- final_vals[, has_data, drop=FALSE]
  if(ncol(final_vals) == 0) return(NULL)
  
  # convert to rwl object
  df_rwl <- as.data.frame(final_vals)
  rownames(df_rwl) <- final_years
  rwl_obj <- as.rwl(df_rwl)
  
  # dplR detrending and biweight chronology
  detrended <- detrend(rwl_obj, method="Spline", nyrs=30, f=0.5)
  chrono_df <- chron(detrended, biweight=TRUE, prewhiten=FALSE)
  
  std_rwi <- chrono_df[, "std"]
  out_years <- as.integer(rownames(chrono_df))
  
  tibble(
    Collection_Name = collection_id,
    Year            = out_years,
    Std_RWI         = std_rwi
  ) %>%
    left_join(meta_df, by="Collection_Name") %>%
    select(
      Collection_Name, Latitude, Longitude,
      Common_Name, Tree_Species_Code,
      Year, shdi1, shdi2, Std_RWI
    )
}

# Batch processing
files <- list.files(
  "D:/SHDI-RWI(SPEI)/data/AGE/Tree ring data/1",
  pattern="\\.xlsx$", full.names=TRUE
)

result_list <- map(files, process_rwi_hybrid) %>% compact()
final_df <- bind_rows(result_list) %>%
  filter(Year >= 1960, Year <= 2023) %>%
  arrange(Collection_Name, Year)

# Output
write_xlsx(final_df, "D:/SHDI-RWI(SPEI)/data/final_output_hybrid.xlsx")
cat("Processing complete. Total records:", nrow(final_df), "\n")
