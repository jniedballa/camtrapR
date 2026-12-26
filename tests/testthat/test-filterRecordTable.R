context("filterRecordTable")

# Load necessary library
library(testthat)

# --- Test Setup ---
# This setup code prepares the data needed for the tests.
# It will be run inside the test blocks to ensure independence.

# Define the path to the sample images
wd_images_ID_species <- system.file("pictures/sample_images_species_dir",
                                    package = "camtrapR")

# --- Test Suite ---

testthat::describe("Core Filtering Logic", {
  
  # Skip all tests in this describe block if ExifTool is not available
  skip_if(Sys.which("exiftool") == "", message = "ExifTool not found, skipping tests.")
  
  # Create the initial, unfiltered record table once for this block
  rec_table <- recordTable(inDir       = wd_images_ID_species,
                           IDfrom      = "directory",
                           minDeltaTime= 0,
                           exclude     = "UNID",
                           timeZone    = "Asia/Kuala_Lumpur")
  
  test_that("filtering with 'lastIndependentRecord' matches the example", {
    # 1. Verify the initial state matches the example
    expect_equal(nrow(rec_table), 55)
    
    # 2. Apply the filtering from the example
    rec_table_filt <- filterRecordTable(recordTable         = rec_table,
                                        minDeltaTime        = 60,
                                        deltaTimeComparedTo = "lastIndependentRecord")
    
    # 3. Verify the final state matches the example
    expect_equal(nrow(rec_table_filt), 39)
    
    # 4. Perform additional checks on the output
    expect_s3_class(rec_table_filt, "data.frame")
    expect_true(all(names(rec_table_filt) %in% names(rec_table))) # Columns should be identical
  })
  
  test_that("filtering with 'lastRecord' is stricter", {
    # 'lastRecord' compares against every previous record, not just independent ones.
    # This should result in fewer (or equal) records than 'lastIndependentRecord'.
    rec_table_filt_last <- filterRecordTable(recordTable         = rec_table,
                                             minDeltaTime        = 60,
                                             deltaTimeComparedTo = "lastRecord")
    
    # For this specific dataset, the result is also 39
    expect_equal(nrow(rec_table_filt_last), 39)
    
    # In general, it must be less than or equal to the other method
    rec_table_filt_independent <- filterRecordTable(recordTable = rec_table,
                                                    minDeltaTime = 60,
                                                    deltaTimeComparedTo = "lastIndependentRecord")
    expect_lte(nrow(rec_table_filt_last), nrow(rec_table_filt_independent))
  })
})


testthat::describe("Edge Cases", {
  
  skip_if(Sys.which("exiftool") == "", message = "ExifTool not found, skipping tests.")
  
  rec_table <- recordTable(inDir = wd_images_ID_species, IDfrom = "directory", minDeltaTime = 0)
  
  test_that("minDeltaTime = 0 returns all records", {
    # A delta time of 0 means no filtering should occur.
    rec_table_filt_zero <- filterRecordTable(recordTable  = rec_table,
                                             minDeltaTime = 0)
    
    expect_equal(nrow(rec_table_filt_zero), nrow(rec_table))
  })
  
  test_that("a very large minDeltaTime returns one record per station/species", {
    # A huge time gap should result in only the very first record for each
    # combination of Station and Species being kept.
    rec_table_filt_large <- filterRecordTable(recordTable  = rec_table,
                                              minDeltaTime = 999999,
                                              deltaTimeComparedTo = "lastRecord")
    
    # Calculate the expected number of rows: one for each unique combo
    expected_rows <- nrow(unique(rec_table[, c("Station", "Species")]))
    
    expect_equal(nrow(rec_table_filt_large), expected_rows)
  })
})


testthat::describe("Input Validation", {
  
  # This describe block does NOT need ExifTool, as it tests inputs, not logic.
  # We create a minimal dummy data frame for these tests.
  dummy_rec_table <- data.frame(
    Station = "S1",
    Species = "A",
    DateTimeOriginal = "2023-01-01 12:00:00"
  )
  
  test_that("it stops for invalid inputs", {
    
    
    # Wrong class for recordTable
    expect_error(
      filterRecordTable(recordTable = as.matrix(dummy_rec_table),
                        minDeltaTime = 60,
                        deltaTimeComparedTo = "lastRecord"),
      regexp = "recordTable must be a data frame"
    )
    
    # Negative minDeltaTime
    expect_error(
      filterRecordTable(recordTable = dummy_rec_table, 
                        minDeltaTime = -10,
                        deltaTimeComparedTo = "lastRecord", 
                        timeZone = "UTC"),
      regexp = "'minDeltaTime' must be a positive number"
    )
    
    # Invalid stationCol
    expect_error(
      filterRecordTable(recordTable = dummy_rec_table, 
                        minDeltaTime = 60, 
                        deltaTimeComparedTo = "lastRecord", 
                        stationCol = "WRONG_COL"),
      regexp = "stationCol is not a column name in recordTable"
    )
    
    # Invalid deltaTimeComparedTo
    expect_error(
      filterRecordTable(recordTable = dummy_rec_table, 
                        minDeltaTime = 60, 
                        deltaTimeComparedTo = "invalid_option",
                        timeZone = "UTC"),
      regexp = "'arg' should be one of"
    )
  })
})


testthat::describe("Duplicate Records and n_images", {
  
  test_that("n_images is 1 per record when minDeltaTime = 0 and removeDuplicateRecords = FALSE", {
    dup_table <- data.frame(
      Station = "StationA",
      Species = "PBE",
      DateTimeOriginal = c("2009-04-21 00:40:00",
                           "2009-04-21 00:40:00",
                           "2009-04-21 00:40:00",
                           "2009-04-21 01:00:00"),
      FileName = c("img1.jpg", "img2.jpg", "img3.jpg", "img4.jpg"),
      count = c(1, 2, 3, 4),
      stringsAsFactors = FALSE
    )
    
    res <- filterRecordTable(recordTable            = dup_table,
                             minDeltaTime           = 0,
                             stationCol             = "Station",
                             removeDuplicateRecords = FALSE,
                             timeZone               = "UTC",
                             eventSummaryColumn     = "count",
                             eventSummaryFunction   = "sum",
                             quiet                  = TRUE)
    
    expect_equal(nrow(res), 4)
    expect_equal(res$n_images, c(1, 1, 1, 1))
    expect_equal(sum(res$n_images), nrow(res))
    expect_equal(res$count_sum, c(1, 2, 3, 4))
  })
  
  test_that("n_images is 1 per record for duplicate timestamps across stations and species", {
    dup_table <- data.frame(
      Station = c("StationA", "StationA", "StationA", "StationB", "StationB"),
      Species = c("PBE", "PBE", "VTA", "PBE", "PBE"),
      DateTimeOriginal = c("2009-04-21 00:40:00",
                           "2009-04-21 00:40:00",
                           "2009-04-21 00:40:00",
                           "2009-04-21 01:00:00",
                           "2009-04-21 01:00:00"),
      FileName = c("img1.jpg", "img2.jpg", "img3.jpg", "img4.jpg", "img5.jpg"),
      stringsAsFactors = FALSE
    )
    
    res <- filterRecordTable(recordTable            = dup_table,
                             minDeltaTime           = 0,
                             stationCol             = "Station",
                             removeDuplicateRecords = FALSE,
                             timeZone               = "UTC",
                             quiet                  = TRUE)
    
    expect_equal(nrow(res), 5)
    expect_equal(res$n_images, rep(1, 5))
    expect_equal(sum(res$n_images), nrow(res))
  })
  
  test_that("n_images is 1 per record with camerasIndependent = TRUE and duplicate timestamps", {
    dup_table <- data.frame(
      Station = "StationA",
      Camera = c("Cam1", "Cam2", "Cam1"),
      Species = "PBE",
      DateTimeOriginal = c("2009-04-21 00:40:00",
                           "2009-04-21 00:40:00",
                           "2009-04-21 00:40:00"),
      FileName = c("img1.jpg", "img2.jpg", "img3.jpg"),
      stringsAsFactors = FALSE
    )
    
    res <- filterRecordTable(recordTable            = dup_table,
                             minDeltaTime           = 0,
                             stationCol             = "Station",
                             cameraCol              = "Camera",
                             camerasIndependent     = TRUE,
                             removeDuplicateRecords = FALSE,
                             timeZone               = "UTC",
                             quiet                  = TRUE)
    
    expect_equal(nrow(res), 3)
    expect_equal(res$n_images, c(1, 1, 1))
    expect_equal(sum(res$n_images), nrow(res))
  })
})