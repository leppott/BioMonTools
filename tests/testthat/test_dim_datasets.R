# Check documented data rows/columns
# Erik.Leppo@tetratech.com
# 2026-11-23
# Used Bing CoPilot to develop script
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

testthat::test_that("dataset dimensions match documentation", {

  # pkg_name <- utils::packageName()
  pkg_name <- "BioMonTools"

  data_sets <- data(package = pkg_name)$results[, "Item"]

  testthat::skip_if(length(data_sets) == 0, "No datasets found")

  rd_db <- tools::Rd_db(pkg_name)
  # rd_db <- tools::Rd_db(system.file("help", package = pkg_name))

  for (data_name in data_sets) {

    testthat::expect_true(
      paste0(data_name, ".Rd") %in% names(rd_db),
      info = paste("No Rd file found for dataset", data_name)
    )

    dat <- get(data_name, envir = asNamespace(pkg_name))

    if (!is.data.frame(dat)) {
      next
    }

    rd_text <- paste(
      capture.output(tools::Rd2txt(rd_db[[paste0(data_name, ".Rd")]])),
      collapse = " "
    )

    pattern <-
      "data frame with\\s+([0-9,]+)\\s+rows\\s+and\\s+([0-9,]+)\\s+variables"

    match <- regexec(pattern, rd_text, ignore.case = TRUE)
    pieces <- regmatches(rd_text, match)[[1]]

    expect_gt(
      length(pieces),
      0,
      info = paste(
        "Could not find documented dimensions for",
        data_name
      )
    )

    documented_rows <- as.integer(gsub(",", "", pieces[2]))
    documented_cols <- as.integer(gsub(",", "", pieces[3]))

    expect_equal(
      nrow(dat),
      documented_rows,
      info = paste("Row count mismatch for", data_name)
    )

    expect_equal(
      ncol(dat),
      documented_cols,
      info = paste("Column count mismatch for", data_name)
    )
  }
})
