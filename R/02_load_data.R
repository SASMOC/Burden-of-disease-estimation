# =============================================================================
# 02_load_data.R — Loads raw morbidity and mortality CSV files
# =============================================================================

load_raw_mm_data <- function(
    path1 = "Morbidity and mortality data/morbidity and mortality data part 1.csv",
    path2 = "Morbidity and mortality data/morbidity and mortality data part 2.csv"
) {
  
  cat("[02_load_data] Loading raw M&M data...\n")
  
  data1 <- suppressMessages(suppressWarnings(vroom(path1, show_col_types = FALSE)))
  data2 <- suppressMessages(suppressWarnings(vroom(path2, show_col_types = FALSE)))
  
  out <- rbind(data1, data2)
  cat("[02_load_data] Combined rows:", nrow(out), "\n")
  
  return(out)
}

message("[02_load_data.R] Loader function ready.")

