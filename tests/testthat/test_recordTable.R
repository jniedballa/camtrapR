context("recordTable")
library(camtrapR)

# run recordTable

wd_images_ID_species <- system.file("pictures/sample_images_species_dir", package = "camtrapR")

rec_table0 <- recordTable(inDir               = wd_images_ID_species,
                          IDfrom                 = "directory",
                          timeZone = "UTC")


rec_table1 <- recordTable(inDir               = wd_images_ID_species,
                          IDfrom                 = "directory",
                          minDeltaTime           = 60,
                          deltaTimeComparedTo    = "lastRecord",
                          writecsv               = FALSE,
                          additionalMetadataTags = c("EXIF:Model", "EXIF:Make"),
                          timeZone               = "Asia/Kuala_Lumpur"
)


# with additionalMetadataTags, event Summary and exclude

rec_table2_1 <- recordTable(inDir               = wd_images_ID_species,
                            IDfrom                 = "directory",
                            minDeltaTime           = 60,
                            deltaTimeComparedTo    = "lastRecord",
                            exclude                = "UNID",
                            writecsv               = FALSE,
                            timeZone               = "Asia/Kuala_Lumpur",
                            additionalMetadataTags = c("EXIF:Model", "EXIF:Make"),
                            eventSummaryColumn     = "EXIF:Make",
                            eventSummaryFunction   = "unique"
)

# with additionalMetadataTags and multiple event summaries

rec_table2_2 <- recordTable(inDir               = wd_images_ID_species,
                            IDfrom                 = "directory",
                            minDeltaTime           = 60,
                            deltaTimeComparedTo    = "lastRecord",
                            exclude                = "UNID",
                            writecsv               = FALSE,
                            timeZone               = "Asia/Kuala_Lumpur",
                            additionalMetadataTags = c("EXIF:Model", "EXIF:Make"),
                            eventSummaryColumn     = c("EXIF:Make", "EXIF:Model"),
                            eventSummaryFunction   = c("unique", "unique")
)


# with removeDuplicateRecords

rec_table3a <- recordTable(inDir              = wd_images_ID_species,
                           IDfrom                 = "directory",
                           minDeltaTime           = 0,
                           exclude                = "UNID",
                           timeZone               = "Asia/Kuala_Lumpur",
                           removeDuplicateRecords = FALSE
)

rec_table3b <- recordTable(inDir              = wd_images_ID_species,
                           IDfrom                 = "directory",
                           minDeltaTime           = 0,
                           exclude                = "UNID",
                           timeZone               = "Asia/Kuala_Lumpur",
                           removeDuplicateRecords = TRUE
)


rec_table4 <- recordTable(inDir                  = wd_images_ID_species,
                          IDfrom                 = "directory",
                          timeZone               = "UTC",
                          video = list(file_formats = c("jpg", "mp4"), 
                                       dateTimeTag = "QuickTime:CreateDate"
                                       )
)

# Test section
  
test_that("recordTable output has correct camtrapR class", {
  expect_is(rec_table0,   "records")
  expect_is(rec_table1,   "records")
  expect_is(rec_table2_1, "records")
  expect_is(rec_table2_2, "records")
  expect_is(rec_table3a,  "records")
  expect_is(rec_table3b,  "records")
  expect_is(rec_table4,   "records")
})

test_that("recordTable output has correct inherited class", {
  expect_is(rec_table0,   "data.frame")
  expect_is(rec_table1,   "data.frame")
  expect_is(rec_table2_1, "data.frame")
  expect_is(rec_table2_2, "data.frame")
  expect_is(rec_table3a,  "data.frame")
  expect_is(rec_table3b,  "data.frame")
  expect_is(rec_table4,   "data.frame")
})


test_that("class is kept after dplyr operations on recordTable output", {
  expect_true("records" %in% class(dplyr::slice(rec_table0, 1:10)))
})


test_that("class is kept after subsetting a recordTable output", {
  expect_true("records" %in% class(rec_table0[1:10, ]))
})

test_that("recordTable output has correct dimensions", {
  expect_equal(dim(rec_table0),   c(56,12))
  expect_equal(dim(rec_table1),   c(40,14))
  expect_equal(dim(rec_table2_1), c(39,15))
  expect_equal(dim(rec_table2_2), c(39,16))
  expect_equal(dim(rec_table3a),  c(67,12))
  expect_equal(dim(rec_table3b),  c(55,12))
  expect_equal(dim(rec_table4),   c(57,12))
})

test_that("removeDuplicateRecords works", {
  expect_equal(anyDuplicated(rec_table3a[, c("Station", "Species", "DateTimeOriginal")]), 12)   # 12 duplicates
  expect_equal(sum(rec_table3a$n_images), nrow(rec_table3a))
  expect_equal(anyDuplicated(rec_table3b[, c("Station", "Species", "DateTimeOriginal")]), 0)    # 0 duplicates
})

test_that("errors are correct", {
  expect_error(recordTable(inDir               = wd_images_ID_species,
                           IDfrom                 = "Directory",
                           timeZone               = "Asia/Kuala_Lumpur"), 
               "'arg' should be one of")
  expect_error(recordTable(inDir               = wd_images_ID_species,
                           IDfrom              = "directory",
                           cameraID            = "directory",
                           timeZone               = "Asia/Kuala_Lumpur"), 
               "camerasIndependent is not defined. It must be defined if cameraID is defined")
  expect_error(recordTable(inDir               = wd_images_ID_species,
                           IDfrom              = "directory",
                           cameraID            = "Filename",
                           camerasIndependent  = TRUE,
                           timeZone               = "Asia/Kuala_Lumpur"), 
               "'arg' should be one of")
})

test_that("time zone message works", {
  expect_message(recordTable(inDir     = wd_images_ID_species,
                             IDfrom    = "directory"),
                 "Warning: timeZone is not specified. Assuming UTC
StationA:      8 images    0 duplicates removed      |=======             |   33%
StationB:     23 images    6 duplicates removed      |=============       |   67%
StationC:     37 images    6 duplicates removed      |====================|  100%")
})


test_that("warnings are correct", {
  
  expect_warning(recordTable(inDir               = wd_images_ID_species,
                             IDfrom                 = "directory",
                             additionalMetadataTags = c("EXIF:Model", "NonExistingTag"),
                             timeZone               = "Asia/Kuala_Lumpur"),
                 " not found in image metadata:  NonExistingTag")
  
})
