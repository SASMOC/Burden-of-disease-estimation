# ============================================================================
# KENYA HEALTH FACILITY CATCHMENT ANALYSIS
# NESTED HIERARCHICAL CATCHMENT AREAS - REFERRAL SYSTEM
# WITH 1KM RESOLUTION AGGREGATION
# PARALLELIZED VERSION
# ============================================================================

# Load required libraries
library(sf)
library(dplyr)
library(tidyr)
library(gdistance)
library(raster)
library(terra)
library(readxl)
library(NoSleepR)
library(foreach)
library(doParallel)

NoSleepR::with_nosleep({
  # ============================================================================
  # CONFIGURATION
  # ============================================================================
  
  # Input paths
  FACILITIES_EXCEL_PATH <- "Geocodes_AllHealthFacilitiesInKenya.xlsx"
  FRICTION_RASTER_PATH <- "KE_FRICTION_SURFACE.tif"
  POPULATION_RASTER_PATH <- "KEN_population_v1_0_gridded.tif"
  
  # Output directory
  OUTPUT_DIR <- "~/Downloads/catchment_results"
  if (!dir.exists(OUTPUT_DIR)) dir.create(OUTPUT_DIR, recursive = TRUE)
  
  # Aggregation settings - convert from ~100m to 1km resolution
  AGGREGATION_FACTOR <- 10  # 100m * 10 = 1km
  
  # Time thresholds by facility level (motorized transport minutes)
  TIME_THRESHOLDS <- list(
    Level6 = 360,   # 6 hours motorized - National Referral (LARGEST catchment)
    Level5 = 120,   # 2 hours motorized - County Referral
    Level4 = 90,    # 1.5 hours motorized - Primary Hospital
    Level3 = 60,    # 1 hour motorized - Health Centre
    Level2 = 30     # 30 minutes motorized - Dispensary (SMALLEST catchment)
  )
  
  # Facility hierarchy order (HIGHEST to LOWEST for referral system)
  FACILITY_HIERARCHY_DESCENDING <- c(
    # "Level6",
    # "Level5",
    # "Level4",
    # "Level3",
    "Level2"
  )
  
  # Kenya approximate extent
  KENYA_EXTENT <- ext(33.5, 42.0, -4.5, 5.5)
  
  # Processing parameters
  BATCH_SIZE <- 10000  # Number of population points per batch
  
  # Keep track of which levels to include (all by default, but can be filtered)
  KEPT_LEVELS <- FACILITY_HIERARCHY_DESCENDING  # Keep all levels
  
  # ============================================================================
  # PARALLELIZATION SETTINGS
  # ============================================================================
  
  # Set to TRUE to enable parallel batch processing (recommended)
  USE_PARALLEL <- TRUE
  
  # Number of cores to use (default: detect cores - 1, minimum 2)
  N_CORES <- max(2, parallel::detectCores() - 1, na.rm = TRUE)
  
  # ============================================================================
  # UTILITY FUNCTIONS
  # ============================================================================
  
  print_header <- function(title, char = "=", width = 60) {
    message("\n", paste(rep(char, width), collapse = ""))
    message(title)
    message(paste(rep(char, width), collapse = ""))
  }
  
  format_number <- function(x) {
    format(round(x), big.mark = ",", scientific = FALSE)
  }
  
  # ============================================================================
  # POPULATION DATA FUNCTIONS WITH AGGREGATION
  # ============================================================================
  
  load_population_data <- function(pop_raster_path, aggregate_to_1km = TRUE) {
    print_header("LOADING POPULATION DATA")
    
    if (!file.exists(pop_raster_path)) {
      stop("Population raster not found at: ", pop_raster_path)
    }
    
    message("Loading population raster from: ", pop_raster_path)
    pop_ras <- rast(pop_raster_path)
    
    message("\nOriginal population raster information:")
    message(sprintf("  Dimensions: %d x %d x %d", nrow(pop_ras), ncol(pop_ras), nlyr(pop_ras)))
    message(sprintf("  Resolution: %.6f degrees (approx. %.0f meters)", 
                    res(pop_ras)[1], res(pop_ras)[1] * 111320))
    
    # Crop to Kenya extent first (reduces processing)
    message("\nCropping to Kenya extent...")
    pop_ras <- crop(pop_ras, KENYA_EXTENT)
    
    # Aggregate to 1km resolution if requested
    if (aggregate_to_1km) {
      message(sprintf("\n🗺️ AGGREGATING POPULATION TO 1km RESOLUTION"))
      message(sprintf("   Aggregation factor: %d x %d", AGGREGATION_FACTOR, AGGREGATION_FACTOR))
      message(sprintf("   Original cells: %s", format_number(ncell(pop_ras))))
      
      # Aggregate raster (sum population within each new cell)
      pop_ras <- aggregate(pop_ras, fact = AGGREGATION_FACTOR, fun = sum, na.rm = TRUE)
      
      message(sprintf("   Aggregated cells: %s", format_number(ncell(pop_ras))))
      message(sprintf("   New resolution: %.6f degrees (approx. %.0f meters)", 
                      res(pop_ras)[1], res(pop_ras)[1] * 111320))
      message(sprintf("   Reduction factor: %.1fx fewer cells", 
                      ncell(pop_ras) / ncell(pop_ras) * AGGREGATION_FACTOR^2))
    }
    
    # Convert to points
    message("\nConverting population raster to points...")
    pop_points <- as.points(pop_ras, values = TRUE, na.rm = TRUE)
    names(pop_points) <- "population"
    
    pop_sf <- st_as_sf(pop_points)
    
    if (is.na(st_crs(pop_sf))) {
      st_crs(pop_sf) <- 4326
    } else {
      pop_sf <- st_transform(pop_sf, 4326)
    }
    
    pop_sf <- pop_sf %>% filter(!is.na(population), population > 0)
    
    total_pop <- sum(pop_sf$population, na.rm = TRUE)
    
    message("\n✓ Population data loaded successfully:")
    message(sprintf("  Population points: %s", format_number(nrow(pop_sf))))
    message(sprintf("  Total population: %s", format_number(total_pop)))
    message(sprintf("  Mean population per point: %.1f", mean(pop_sf$population, na.rm = TRUE)))
    
    return(list(
      raster = pop_ras,
      points = pop_sf,
      total_population = total_pop,
      original_resolution = "~100m",
      aggregated_resolution = "~1km"
    ))
  }
  
  # ============================================================================
  # HEALTH FACILITIES DATA FUNCTIONS
  # ============================================================================
  
  standardize_facility_level <- function(level_name) {
    case_when(
      grepl("Level 6|Level6|Teaching|Referral|National", level_name, ignore.case = TRUE) ~ "Level6",
      grepl("Level 5|Level5|Secondary|County", level_name, ignore.case = TRUE) ~ "Level5",
      grepl("Level 4|Level4|Primary|Sub[ -]County", level_name, ignore.case = TRUE) ~ "Level4",
      grepl("Level 3|Level3|Health Centre", level_name, ignore.case = TRUE) ~ "Level3",
      grepl("Level 2|Level2|Dispensary|Clinic", level_name, ignore.case = TRUE) ~ "Level2",
      TRUE ~ "Level2"
    )
  }
  
  load_health_facilities <- function(excel_path) {
    print_header("LOADING HEALTH FACILITIES")
    
    if (!file.exists(excel_path)) {
      stop("Facilities file not found: ", excel_path)
    }
    
    facilities_raw <- read_excel(excel_path, sheet = 1)
    message(sprintf("Loaded %d records", nrow(facilities_raw)))
    
    facilities <- facilities_raw %>%
      filter(!is.na(latitude), !is.na(longitude),
             latitude != "Missing", longitude != "Missing") %>%
      mutate(
        latitude = as.numeric(latitude),
        longitude = as.numeric(longitude),
        keph_level = standardize_facility_level(keph_level_name),
        facility_id = ifelse(is.na(code) | code == "Missing",
                             paste0(keph_level, "_", row_number()),
                             as.character(code))
      ) %>%
      filter(between(latitude, -5, 6), between(longitude, 33, 42))
    
    message(sprintf("✓ After cleaning: %d facilities", nrow(facilities)))
    
    facilities_by_level <- list()
    for (level in c("Level6", "Level5", "Level4", "Level3", "Level2")) {
      facilities_by_level[[level]] <- facilities %>%
        filter(keph_level == level) %>%
        st_as_sf(coords = c("longitude", "latitude"), crs = 4326)
      
      message(sprintf("  %s: %d facilities", level, nrow(facilities_by_level[[level]])))
    }
    
    return(facilities_by_level)
  }
  
  # ============================================================================
  # FRICTION SURFACE FUNCTIONS
  # ============================================================================
  
  load_friction_surface <- function(friction_path) {
    print_header("LOADING FRICTION SURFACE")
    
    if (!file.exists(friction_path)) {
      stop("Friction surface not found at: ", friction_path)
    }
    
    friction_ras <- rast(friction_path)
    message("✓ Friction surface loaded successfully")
    message(sprintf("  Dimensions: %d x %d", nrow(friction_ras), ncol(friction_ras)))
    message(sprintf("  Resolution: %s x %s", res(friction_ras)[1], res(friction_ras)[2]))
    
    return(friction_ras)
  }
  
  # ============================================================================
  # TRANSITION SURFACE FUNCTIONS
  # ============================================================================
  
  build_transition_surface <- function(friction_raster) {
    print_header("BUILDING TRANSITION SURFACE", "-")
    
    message("Converting friction raster to gdistance format...")
    fric_r <- raster(friction_raster)
    
    message("Creating transition matrix (16 directions)...")
    message("This may take several minutes...")
    tr <- transition(fric_r, function(x) 1 / mean(x), directions = 16)
    
    message("Applying geo-correction...")
    tr <- geoCorrection(tr, type = "c", multpl = FALSE)
    
    message("✓ Transition surface complete")
    return(tr)
  }
  
  # ============================================================================
  # BATCH CATCHMENT ANALYSIS FUNCTIONS (OPTIMIZED FOR PARALLEL)
  # ============================================================================
  
  #' Process a single batch of population points (used by parallel workers)
  #' 
  #' @param pop_batch_sf sf data frame with population points (must have pop_id)
  #' @param facilities_sp SpatialPointsDataFrame of facilities
  #' @param transition_obj gdistance transition object
  #' @param time_threshold numeric travel time threshold (minutes)
  #' @return data.frame with results for the batch
  process_single_batch <- function(pop_batch_sf, facilities_sp, transition_obj, time_threshold) {
    # Convert population batch to Spatial
    pop_sp <- as(pop_batch_sf, "Spatial")
    
    # Compute cost distance matrix (n_pop x n_facilities)
    tt_matrix <- costDistance(transition_obj, pop_sp, facilities_sp)
    
    # Find minimum travel time and nearest facility for each point
    min_times <- apply(tt_matrix, 1, min, na.rm = TRUE)
    min_facilities <- apply(tt_matrix, 1, which.min)
    
    # Get facility IDs from the Spatial object
    facility_ids <- facilities_sp$facility_id
    
    # Create results for this batch
    batch_results <- data.frame(
      pop_id = pop_batch_sf$pop_id,
      nearest_facility = facility_ids[min_facilities],
      travel_time = min_times,
      population = pop_batch_sf$population,
      in_catchment = min_times <= time_threshold,
      stringsAsFactors = FALSE
    )
    
    return(batch_results)
  }
  
  #' Process catchment for a facility level with parallel batch processing
  process_catchment_level_optimized <- function(pop_points_sf, facilities_sf, level_name, 
                                                time_threshold, transition_obj, total_population,
                                                all_catchment_results = NULL,
                                                use_parallel = USE_PARALLEL,
                                                n_cores = N_CORES) {
    
    message("\n", paste(rep("═", 70), collapse = ""))
    message(sprintf("🏥 PROCESSING LEVEL: %s", level_name))
    message(paste(rep("═", 70), collapse = ""))
    
    # Display threshold information
    if (level_name == "Level6") {
      message("   📍 NATIONAL REFERRAL HOSPITALS (Highest Level)")
      message("   ⏱ Time threshold: 360 minutes motorized")
      message("   🌍 CATCHMENT TYPE: National coverage")
      message("   📊 Facilities: 6 national referral hospitals")
    } else if (level_name == "Level5") {
      message("   📍 COUNTY REFERRAL HOSPITALS")
      message("   ⏱ Time threshold: 120 minutes motorized")
      message("   🏙️ CATCHMENT TYPE: County coverage")
      message("   📊 Facilities: 29 county referral hospitals")
    } else if (level_name == "Level4") {
      message("   📍 PRIMARY HOSPITALS")
      message("   ⏱ Time threshold: 90 minutes motorized")
      message("   🏘️ CATCHMENT TYPE: Sub-County coverage")
      message("   📊 Facilities: 983 primary hospitals")
    } else if (level_name == "Level3") {
      message("   📍 HEALTH CENTRES")
      message("   ⏱ Time threshold: 60 minutes motorized")
      message("   🏡 CATCHMENT TYPE: Ward/Local coverage")
      message("   📊 Facilities: 2,679 health centres")
    } else if (level_name == "Level2") {
      message("   📍 DISPENSARIES & CLINICS (Lowest Level)")
      message("   ⏱ Time threshold: 30 minutes motorized")
      message("   🏠 CATCHMENT TYPE: Community coverage")
      message("   📊 Facilities: 12,740 dispensaries")
    }
    
    message(sprintf("\n📊 Total population points: %s", format_number(nrow(pop_points_sf))))
    message(sprintf("🏥 Facilities in this level: %d", nrow(facilities_sf)))
    
    if (nrow(facilities_sf) == 0) {
      message("⚠ No facilities in this level - skipping")
      return(list(
        assigned = data.frame(),
        catchment_results = data.frame(),
        summary = data.frame()
      ))
    }
    
    # Add pop_id to population points if not already present
    if (!"pop_id" %in% names(pop_points_sf)) {
      pop_points_sf$pop_id <- seq_len(nrow(pop_points_sf))
    }
    
    # Pre-convert facilities to Spatial (reused across batches)
    facilities_sp <- as(facilities_sf, "Spatial")
    
    # Determine batches
    n_points <- nrow(pop_points_sf)
    n_batches <- ceiling(n_points / BATCH_SIZE)
    message(sprintf("\n🔄 Processing in %d batches of %s points each...", 
                    n_batches, format_number(BATCH_SIZE)))
    
    # Create list of batch indices
    batch_indices <- split(seq_len(n_points), ceiling(seq_len(n_points) / BATCH_SIZE))
    
    # Function to process a single batch given its indices
    process_batch_by_indices <- function(idx_vec) {
      pop_batch <- pop_points_sf[idx_vec, ]
      process_single_batch(pop_batch, facilities_sp, transition_obj, time_threshold)
    }
    
    batch_start_time <- Sys.time()
    
    # PARALLEL OR SEQUENTIAL PROCESSING
    if (use_parallel && n_batches > 1 && n_cores > 1) {
      message(sprintf("   🚀 Using parallel processing with %d cores", n_cores))
      
      # Detect OS to choose appropriate parallel backend
      if (.Platform$OS.type == "unix") {
        # Use mclapply (forking) on Unix-like systems (Linux, Mac)
        # This shares memory efficiently and avoids exporting large objects
        message("   Using mclapply (forking) for parallel execution")
        all_batch_results <- parallel::mclapply(
          batch_indices,
          process_batch_by_indices,
          mc.cores = n_cores,
          mc.preschedule = TRUE,
          mc.cleanup = TRUE
        )
      } else {
        # Windows: use doParallel cluster
        message("   Using doParallel cluster for parallel execution (Windows)")
        # Register cluster
        cl <- makeCluster(n_cores)
        registerDoParallel(cl)
        
        # Export required objects and packages to workers
        clusterExport(cl, c("process_single_batch", "facilities_sp", "transition_obj", 
                            "time_threshold", "BATCH_SIZE", "pop_points_sf"),
                      envir = environment())
        clusterEvalQ(cl, {
          library(sf)
          library(gdistance)
          library(dplyr)
        })
        
        # Parallel foreach loop
        all_batch_results <- foreach(
          idx_vec = batch_indices,
          .combine = c,
          .packages = c("gdistance", "sf", "dplyr")
        ) %dopar% {
          list(process_batch_by_indices(idx_vec))
        }
        
        # Stop cluster
        stopCluster(cl)
        
        # Flatten list (foreach returns list of lists)
        all_batch_results <- unlist(all_batch_results, recursive = FALSE)
      }
      
      # Check for errors in parallel execution
      if (any(sapply(all_batch_results, inherits, "try-error"))) {
        warning("Some batches failed in parallel mode, falling back to sequential")
        # Fallback to sequential
        all_batch_results <- list()
        for (idx_vec in batch_indices) {
          all_batch_results <- c(all_batch_results, list(process_batch_by_indices(idx_vec)))
        }
      }
    } else {
      # Sequential fallback
      message("   Processing sequentially (parallel disabled or insufficient cores)")
      all_batch_results <- list()
      for (i in seq_along(batch_indices)) {
        idx_vec <- batch_indices[[i]]
        message(sprintf("     Batch %d of %d...", i, length(batch_indices)))
        batch_res <- process_batch_by_indices(idx_vec)
        all_batch_results <- c(all_batch_results, list(batch_res))
      }
    }
    
    batch_end_time <- Sys.time()
    message(sprintf("   ✓ Batch processing completed in %.1f seconds", 
                    difftime(batch_end_time, batch_start_time, units = "secs")))
    
    # Combine all batch results
    message("\n📊 Combining results...")
    catchment_results <- bind_rows(all_batch_results)
    
    # Summarize by facility
    facility_summary <- catchment_results %>%
      filter(in_catchment == TRUE) %>%
      group_by(nearest_facility) %>%
      summarise(
        population_served = sum(population, na.rm = TRUE),
        mean_travel_time = mean(travel_time, na.rm = TRUE),
        min_travel_time = min(travel_time, na.rm = TRUE),
        max_travel_time = max(travel_time, na.rm = TRUE),
        n_pop_points = n(),
        .groups = 'drop'
      )
    
    # Add facility attributes
    facility_summary <- facilities_sf %>%
      st_drop_geometry() %>%
      left_join(facility_summary, by = c("facility_id" = "nearest_facility")) %>%
      mutate(
        population_served = replace_na(population_served, 0),
        n_pop_points = replace_na(n_pop_points, 0),
        level = level_name,
        time_threshold_minutes = time_threshold,
        catchment_type = case_when(
          level_name == "Level6" ~ "National Referral",
          level_name == "Level5" ~ "County Referral",
          level_name == "Level4" ~ "Primary Hospital",
          level_name == "Level3" ~ "Health Centre",
          level_name == "Level2" ~ "Dispensary"
        )
      ) %>%
      arrange(desc(population_served))
    
    total_in_catchment <- sum(catchment_results$population[catchment_results$in_catchment], na.rm = TRUE)
    pct_of_total <- 100 * total_in_catchment / total_population
    
    # Print results
    message(sprintf("\n✓ CATCHMENT RESULTS FOR %s:", level_name))
    message(sprintf("   Population within catchment: %s", format_number(total_in_catchment)))
    message(sprintf("   Percentage of Kenya population: %.1f%%", pct_of_total))
    message(sprintf("   Facilities with population: %d / %d", 
                    sum(facility_summary$population_served > 0), nrow(facility_summary)))
    
    # Show top facilities
    top_facilities <- facility_summary %>%
      filter(population_served > 0) %>%
      head(5)
    
    if (nrow(top_facilities) > 0) {
      message("\n   🏆 TOP 5 FACILITIES by population served:")
      for (i in seq_len(nrow(top_facilities))) {
        message(sprintf("      %d. %s", i, substr(top_facilities$official_name[i], 1, 40)))
        message(sprintf("         → %s people (avg travel: %.1f minutes)", 
                        format_number(top_facilities$population_served[i]),
                        top_facilities$mean_travel_time[i]))
      }
    }
    
    return(list(
      assigned = facility_summary,
      catchment_results = catchment_results,
      summary = data.frame(
        level = level_name,
        catchment_type = case_when(
          level_name == "Level6" ~ "National Referral",
          level_name == "Level5" ~ "County Referral",
          level_name == "Level4" ~ "Primary Hospital",
          level_name == "Level3" ~ "Health Centre",
          level_name == "Level2" ~ "Dispensary"
        ),
        facilities = nrow(facilities_sf),
        facilities_with_pop = sum(facility_summary$population_served > 0),
        population_in_catchment = total_in_catchment,
        pct_of_total = pct_of_total,
        time_threshold_minutes = time_threshold
      )
    ))
  }
  
  # ============================================================================
  # RESULTS SAVING FUNCTIONS - UPDATED FOR INDIVIDUAL LEVEL SAVING
  # ============================================================================
  
  #' Save results for a single level immediately after processing
  save_level_results <- function(level_name, level_results, output_dir) {
    if (is.null(level_results) || nrow(level_results$assigned) == 0) {
      message(sprintf("⚠ No results to save for %s", level_name))
      return(FALSE)
    }
    
    # Save facility summary for this level
    facility_output <- file.path(output_dir, sprintf("kenya_catchment_%s_facilities.csv", tolower(level_name)))
    write.csv(level_results$assigned, facility_output, row.names = FALSE)
    message(sprintf("  ✓ Saved facility results: %s", basename(facility_output)))
    
    # Save detailed catchment results (population points assignment)
    if (nrow(level_results$catchment_results) > 0) {
      catchment_output <- file.path(output_dir, sprintf("kenya_catchment_%s_detailed.csv", tolower(level_name)))
      # Only save a subset to reduce file size
      detailed_save <- level_results$catchment_results %>%
        dplyr::select(pop_id, nearest_facility, travel_time, population, in_catchment)
      write.csv(detailed_save, catchment_output, row.names = FALSE)
      message(sprintf("  ✓ Saved detailed catchment: %s", basename(catchment_output)))
    }
    
    # Save summary for this level
    if (nrow(level_results$summary) > 0) {
      summary_output <- file.path(output_dir, sprintf("kenya_catchment_%s_summary.csv", tolower(level_name)))
      write.csv(level_results$summary, summary_output, row.names = FALSE)
      message(sprintf("  ✓ Saved level summary: %s", basename(summary_output)))
    }
    
    return(TRUE)
  }
  
  #' Save combined results from all levels
  save_combined_results <- function(all_results_list, all_summaries_list, output_dir, total_population) {
    print_header("SAVING COMBINED RESULTS")
    
    # Combine all facility assignments
    all_facilities <- bind_rows(all_results_list)
    
    # Save master facility file
    master_facility_output <- file.path(output_dir, "kenya_referral_catchment_all_facilities.csv")
    write.csv(all_facilities, master_facility_output, row.names = FALSE)
    message(sprintf("✓ Saved: %s (%d facilities total)", 
                    basename(master_facility_output), nrow(all_facilities)))
    
    # Combine all summaries
    combined_summary <- bind_rows(all_summaries_list)
    
    # Add cumulative population (nested hierarchy)
    combined_summary <- combined_summary %>%
      arrange(factor(level, levels = FACILITY_HIERARCHY_DESCENDING)) %>%
      mutate(
        population_not_in_higher_level = population_in_catchment - lag(population_in_catchment, default = 0),
        pct_unique_to_this_level = 100 * population_not_in_higher_level / total_population,
        cumulative_population_covered = population_in_catchment,
        cumulative_pct_coverage = pct_of_total
      )
    
    # Save combined summary
    summary_output <- file.path(output_dir, "kenya_referral_catchment_combined_summary.csv")
    write.csv(combined_summary, summary_output, row.names = FALSE)
    message(sprintf("✓ Saved: %s", basename(summary_output)))
    
    # Create a master log of all kept levels
    kept_levels_log <- data.frame(
      level = names(all_results_list),
      order_in_hierarchy = seq_along(all_results_list),
      facilities_processed = sapply(all_results_list, nrow),
      timestamp = Sys.time()
    )
    
    log_output <- file.path(output_dir, "kenya_catchment_analysis_log.csv")
    write.csv(kept_levels_log, log_output, row.names = FALSE)
    message(sprintf("✓ Saved: %s", basename(log_output)))
    
    return(combined_summary)
  }
  
  print_final_report <- function(total_population, combined_summary, kept_levels) {
    print_header("KENYA REFERRAL CATCHMENT SYSTEM - FINAL REPORT", "═", 80)
    
    message(sprintf("\n📊 TOTAL KENYA POPULATION: %s\n", format_number(total_population)))
    message("🏥 REFERRAL HIERARCHY (Top-Down):\n")
    message(sprintf("   Levels processed: %s", paste(kept_levels, collapse = " → ")))
    message("")
    
    for (i in seq_len(nrow(combined_summary))) {
      level <- combined_summary$level[i]
      type <- combined_summary$catchment_type[i]
      pop <- combined_summary$population_in_catchment[i]
      pct <- combined_summary$pct_of_total[i]
      unique_pop <- combined_summary$population_not_in_higher_level[i]
      unique_pct <- combined_summary$pct_unique_to_this_level[i]
      
      if (level == "Level6") {
        message(sprintf("🔴 %s - %s (360 minutes)", level, type))
        message(sprintf("   Total catchment: %s (%.1f%% of Kenya)", format_number(pop), pct))
        message(sprintf("   Unique to this level: %s (%.1f%%)", format_number(unique_pop), unique_pct))
      } else if (level == "Level5") {
        message(sprintf("\n🟠 %s - %s (120 minutes)", level, type))
        message(sprintf("   Total catchment: %s (%.1f%% of Kenya)", format_number(pop), pct))
        message(sprintf("   Unique to this level: %s (%.1f%%)", format_number(unique_pop), unique_pct))
      } else if (level == "Level4") {
        message(sprintf("\n🟡 %s - %s (90 minutes)", level, type))
        message(sprintf("   Total catchment: %s (%.1f%% of Kenya)", format_number(pop), pct))
        message(sprintf("   Unique to this level: %s (%.1f%%)", format_number(unique_pop), unique_pct))
      } else if (level == "Level3") {
        message(sprintf("\n🟢 %s - %s (60 minutes)", level, type))
        message(sprintf("   Total catchment: %s (%.1f%% of Kenya)", format_number(pop), pct))
        message(sprintf("   Unique to this level: %s (%.1f%%)", format_number(unique_pop), unique_pct))
      } else if (level == "Level2") {
        message(sprintf("\n🔵 %s - %s (30 minutes)", level, type))
        message(sprintf("   Total catchment: %s (%.1f%% of Kenya)", format_number(pop), pct))
        message(sprintf("   Unique to this level: %s (%.1f%%)", format_number(unique_pop), unique_pct))
      }
    }
    
    # Calculate uncovered population
    max_coverage <- max(combined_summary$population_in_catchment)
    uncovered <- total_population - max_coverage
    
    message("\n" + paste(rep("═", 80), collapse = ""))
    message("📈 SUMMARY:")
    message(paste(rep("═", 80), collapse = ""))
    
    if (uncovered > 0) {
      message(sprintf("\n⚠️ Population NOT covered: %s (%.1f%%)", 
                      format_number(uncovered), 100 * uncovered / total_population))
    } else {
      message("\n🎉 ALL POPULATION IS COVERED by the referral system!")
    }
    
    message("\n✅ Analysis complete!")
    message(sprintf("📂 Results saved to: %s", OUTPUT_DIR))
    message("\n📁 FILES GENERATED:")
    message("   • Individual level files (saved after each level)")
    message("   • Combined master files with all levels")
    message("   • Detailed catchment assignments per level")
    message("   • Summary statistics for each level and combined")
  }
  
  # ============================================================================
  # MAIN EXECUTION - UPDATED WITH INDIVIDUAL LEVEL SAVING
  # ============================================================================
  
  run_referral_catchment_analysis <- function(keep_levels = KEPT_LEVELS) {
    
    # Check required files
    if (!file.exists(FACILITIES_EXCEL_PATH)) {
      stop("Facilities file not found: ", FACILITIES_EXCEL_PATH)
    }
    
    if (!file.exists(FRICTION_RASTER_PATH)) {
      stop("Friction surface not found: ", FRICTION_RASTER_PATH)
    }
    
    if (!file.exists(POPULATION_RASTER_PATH)) {
      stop("Population raster not found: ", POPULATION_RASTER_PATH)
    }
    
    # Welcome message
    message("\n", paste(rep("═", 80), collapse = ""))
    message("🏥 KENYA HEALTH FACILITY CATCHMENT ANALYSIS")
    message("📍 REFERRAL HIERARCHY WITH 1KM RESOLUTION")
    message(paste(rep("═", 80), collapse = ""))
    
    message("\n📋 PROCESSING STRATEGY:")
    message("   • Original population resolution: ~100m (too detailed)")
    message("   • Aggregating to 1km resolution for optimal processing")
    message("   • Batch processing: ", format_number(BATCH_SIZE), " points per batch")
    message("   • Referral hierarchy: Level 6 → Level 5 → Level 4 → Level 3 → Level 2")
    message("   • Individual level results saved immediately after processing")
    message(sprintf("   • Keeping levels: %s\n", paste(keep_levels, collapse = ", ")))
    if (USE_PARALLEL && N_CORES > 1) {
      message(sprintf("   • PARALLEL PROCESSING ENABLED: using %d cores for batch processing", N_CORES))
    } else {
      message("   • Parallel processing disabled (sequential mode)")
    }
    
    # Load data with aggregation
    pop_data <- load_population_data(POPULATION_RASTER_PATH, aggregate_to_1km = TRUE)
    facilities_by_level <- load_health_facilities(FACILITIES_EXCEL_PATH)
    friction_ras <- load_friction_surface(FRICTION_RASTER_PATH)
    
    # Align CRS
    message("\n🔄 Aligning coordinate systems...")
    target_crs <- crs(friction_ras)
    pop_sf <- st_transform(pop_data$points, target_crs)
    
    for (level in names(facilities_by_level)) {
      if (nrow(facilities_by_level[[level]]) > 0) {
        facilities_by_level[[level]] <- st_transform(facilities_by_level[[level]], target_crs)
      }
    }
    message("✓ CRS alignment complete")
    
    # Build transition surface
    transition_surface <- build_transition_surface(friction_ras)
    
    # Process levels from HIGHEST to LOWEST, but only those in keep_levels
    print_header("STARTING REFERRAL CATCHMENT ANALYSIS")
    
    all_results <- list()
    all_summaries <- list()
    
    # Keep track of which population points have been assigned to higher levels
    # This is useful for nested catchment analysis
    current_pop_points <- pop_sf
    
    for (level in FACILITY_HIERARCHY_DESCENDING) {
      # Check if this level should be processed
      if (!(level %in% keep_levels)) {
        message(sprintf("\n⚠️ Skipping %s (not in kept levels list)", level))
        next
      }
      
      # Process the level with parallel option
      result <- process_catchment_level_optimized(
        pop_points_sf = current_pop_points,
        facilities_sf = facilities_by_level[[level]],
        level_name = level,
        time_threshold = TIME_THRESHOLDS[[level]],
        transition_obj = transition_surface,
        total_population = pop_data$total_population,
        use_parallel = USE_PARALLEL,
        n_cores = N_CORES
      )
      
      # Store results if not empty
      if (nrow(result$assigned) > 0) {
        all_results[[level]] <- result$assigned
        all_summaries[[level]] <- result$summary
        
        # SAVE RESULTS IMMEDIATELY FOR THIS LEVEL
        message(sprintf("\n💾 Saving results for %s...", level))
        save_level_results(level, result, OUTPUT_DIR)
        
        # Optional: Update current_pop_points to exclude already covered areas
        # This creates truly nested catchments where lower levels only serve uncovered areas
        # Uncomment the following lines if you want nested exclusive catchments
        # covered_pop_ids <- result$catchment_results$pop_id[result$catchment_results$in_catchment]
        # current_pop_points <- current_pop_points %>%
        #   filter(!(pop_id %in% covered_pop_ids))
        # message(sprintf("   Remaining population points for lower levels: %s", 
        #                 format_number(nrow(current_pop_points))))
      } else {
        message(sprintf("\n⚠️ No results generated for %s", level))
      }
      
      # Clear memory between levels
      gc()
    }
    
    # Save combined results from all levels
    if (length(all_results) > 0) {
      combined_summary <- save_combined_results(all_results, all_summaries, OUTPUT_DIR, pop_data$total_population)
      
      # Print final report
      print_final_report(pop_data$total_population, combined_summary, names(all_results))
    } else {
      message("\n❌ No results were generated for any level!")
    }
    
    return(list(
      results = all_results,
      summaries = all_summaries,
      total_population = pop_data$total_population
    ))
  }
  
  # ============================================================================
  # EXECUTE ANALYSIS
  # ============================================================================
  
  # Set memory limit
  if (mem.maxVSize() < 32 * 1024^3) {
    mem.maxVSize(32 * 1024^3)
    message("Increased memory limit to 32GB")
  }
  
  # RUN ANALYSIS WITH ALL LEVELS
  message("\n🚀 Starting Kenya Health Facility Catchment Analysis...")
  
  # Option 1: Run with all levels
  catchment_results <- run_referral_catchment_analysis(keep_levels = c("Level6", "Level5", "Level4", "Level3", "Level2"))
  
  # Option 2: If you want to keep only specific levels (e.g., only Level 5 and above)
  # catchment_results <- run_referral_catchment_analysis(keep_levels = c("Level6", "Level5", "Level4"))
  
  # Option 3: If you want to run only the lowest levels
  # catchment_results <- run_referral_catchment_analysis(keep_levels = c("Level3", "Level2"))
  
  # Print final summary
  message("\n🎉 ANALYSIS COMPLETE!")
  message(sprintf("📂 All results saved to: %s", OUTPUT_DIR))
  
  # Display saved files
  if (dir.exists(OUTPUT_DIR)) {
    saved_files <- list.files(OUTPUT_DIR, pattern = "\\.csv$")
    message("\n📁 Generated files:")
    for (file in saved_files) {
      file_size <- file.info(file.path(OUTPUT_DIR, file))$size / 1024  # Size in KB
      message(sprintf("   • %s (%.1f KB)", file, file_size))
    }
  }
  
  # Summary of processed levels
  if (length(catchment_results$results) > 0) {
    message("\n📊 PROCESSED LEVELS SUMMARY:")
    for (level in names(catchment_results$results)) {
      message(sprintf("   %s: %d facilities", 
                      level, nrow(catchment_results$results[[level]])))
    }
  }
})
