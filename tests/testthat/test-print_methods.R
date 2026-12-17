library(testthat)
library(dplyr)
library(tidyr)

library(tidyprint)

# Example SummarizedExperiment data from the airway package

data(se_airway)

# test for default print
test_that("Default print works", {
  expect_output(print(se_airway), "A SummarizedExperiment-tibble abstraction:")
})

test_that("Print works with n", {
  expect_output(print(se_airway, n = 5), "A SummarizedExperiment-tibble abstraction:")
})

# test for message
test_that("tidy_message works correctly", {
  expect_message(tidy_message("Test info message"), "says: Test info message")
})

test_that("tidy_message frequency once is shown once per session", {
  id <- "tidyprint-test-frequency-once"
  rlang::reset_message_verbosity(id)

  expect_message(
    tidy_message("Once-only message", frequency = "once", frequency_id = id),
    "Once-only message"
  )
  expect_no_message(
    tidy_message("Once-only message", frequency = "once", frequency_id = id)
  )

  rlang::reset_message_verbosity(id)
})

# test for pasilla (regression test for subsetting error)
# Previously triggered with 7-sample data:
# "Can't subset elements past the end. Locations 136, 137, 138, 139, and 140 don't exist. There are only 7 elements."
test_that("pasilla prints without subsetting error", {
  tidy_print_on()
  counts_path <- system.file("extdata", "pasilla_gene_counts.tsv", package = "pasilla")
  anno_path <- system.file("extdata", "pasilla_sample_annotation.csv", package = "pasilla")

  counts <- read.delim(counts_path, check.names = FALSE)
  rownames(counts) <- counts$gene_id
  counts$gene_id <- NULL

  anno <- read.csv(anno_path, row.names = 1, check.names = FALSE)
  rownames(anno) <- sub("fb$", "", rownames(anno))
  anno <- anno[colnames(counts), c("condition", "type"), drop = FALSE]

  pasilla_se <- SummarizedExperiment::SummarizedExperiment(
    assays = list(counts = as.data.frame(counts)),
    colData = S4Vectors::DataFrame(anno)
  )

  expect_no_error(show(pasilla_se))
})

# https://github.com/tidyomics/tidyprint/issues/34
# vec_rep_each() refuses a CompressedSplitDFrameList, and sizing it warns that
# dim() / nrow() / ncol() on a DataFrameList are deprecated.
test_that("nested SplitDataFrameList metadata prints", {
  tidy_print_on()

  n_samples <- 6L
  tcr <- IRanges::SplitDataFrameList(rep(
    list(S4Vectors::DataFrame(chain = c("TRA", "TRB"), cdr3 = c("A", "B"))),
    n_samples
  ))
  exons <- IRanges::SplitDataFrameList(list(
    S4Vectors::DataFrame(id = c("e1", "e1b")),
    S4Vectors::DataFrame(id = "e2")
  ))

  # `$<-` keeps the SplitDataFrameList nested. The DataFrame() constructor
  # expands it into one column per inner field, which is a different object.
  se <- SummarizedExperiment::SummarizedExperiment(
    assays = list(counts = matrix(0, nrow = 2, ncol = n_samples))
  )
  rownames(se) <- c("g1", "g2")
  colnames(se) <- paste0("s", seq_len(n_samples))

  row_data <- SummarizedExperiment::rowData(se)
  row_data$exon <- exons
  se <- SummarizedExperiment::`rowData<-`(se, value = row_data)

  col_data <- SummarizedExperiment::colData(se)
  col_data$cluster <- S4Vectors::Rle(rep(letters[1:2], length.out = n_samples))
  col_data$tcr <- tcr
  se <- SummarizedExperiment::`colData<-`(se, value = col_data)

  expect_no_warning(
    expect_output(show(se), "TRA:A,TRB:B")
  )
  expect_output(show(se), "e1,e1b")
})
