# Test qc_taxa_phylo

testthat::test_that("qc_taxa_phylo drops all-NA phylo columns without crashing", {
  df <- data.frame(
    FinalID = c("Arthropoda", "Insecta", "Diptera", "Diptera"),
    Phylum = c("Arthropoda", "Arthropoda", "Arthropoda", "Chordata"),
    Subphylum = NA,
    Class = c(NA, "Insecta", "Insecta", "Insecta"),
    stringsAsFactors = FALSE
  )

  res <- testthat::expect_no_error(
    qc_taxa_phylo(df, phylo_names = c("Phylum", "Subphylum", "Class"))
  )

  testthat::expect_false("Subphylum" %in% levels(res$phylo_as_finalid$phylo_level))
  testthat::expect_equal(nrow(res$unique_parent), 1L)
  testthat::expect_equal(res$unique_parent$child_name, "Insecta")
  testthat::expect_equal(res$unique_parent$child_rank, "Class")
  testthat::expect_equal(res$unique_parent$parent_rank, "Phylum")
})

testthat::test_that("qc_taxa_phylo handles <= 1 remaining non-NA phylo column", {
  df_one <- data.frame(
    FinalID = c("Arthropoda", "TaxB"),
    Phylum = c("Arthropoda", "Arthropoda"),
    Subphylum = NA,
    Class = NA_character_,
    stringsAsFactors = FALSE
  )

  res_one <- testthat::expect_no_error(
    qc_taxa_phylo(df_one, phylo_names = c("Phylum", "Subphylum", "Class"))
  )
  testthat::expect_null(res_one$unique_parent)
  testthat::expect_null(res_one$phylo_unique_rank)
  testthat::expect_equal(res_one$finalid_as_phylo$FinalID, "TaxB")

  df_none <- data.frame(
    FinalID = c("TaxA", "TaxB"),
    Phylum = NA,
    Class = NA_character_,
    stringsAsFactors = FALSE
  )

  res_none <- testthat::expect_no_error(
    qc_taxa_phylo(df_none, phylo_names = c("Phylum", "Class"))
  )
  testthat::expect_null(res_none$unique_parent)
  testthat::expect_null(res_none$phylo_unique_rank)
  testthat::expect_equal(nrow(res_none$phylo_as_finalid), 0L)
  testthat::expect_equal(nrow(res_none$finalid_as_phylo), 2L)
  testthat::expect_equal(nrow(res_none$min_length), 0L)
})

testthat::test_that("qc_taxa_phylo with all-NA column matches omitting that column", {
  df_base <- BioMonTools::TaxaMaster_Ben_BCG_PacNW
  phylo_base <- c("Phylum", "SubPhylum", "Class", "SubClass", "Order", "Family", "Genus")
  res_base <- qc_taxa_phylo(df_base, finalid = "TaxaID", phylo_names = phylo_base)

  df_empty <- df_base
  df_empty[["EmptyRank"]] <- NA
  phylo_empty <- c("Phylum", "SubPhylum", "EmptyRank", "Class", "SubClass", "Order", "Family", "Genus")
  res_empty <- testthat::expect_no_error(
    qc_taxa_phylo(df_empty, finalid = "TaxaID", phylo_names = phylo_empty)
  )

  testthat::expect_equal(res_empty, res_base)
})
