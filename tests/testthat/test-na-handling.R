# NA/NaN handling tests for tidyHeatmap annotations

test_that("NA/NaN handling in discrete and grouped annotations", {
  library(tidyHeatmap)
  library(dplyr)

  # Create test data with NA values in a discrete annotation
  test_data <- tibble::tibble(
    sample = c("s1", "s2", "s3", "s4"),
    gene = c("g1", "g1", "g1", "g1"),
    value = c(1.5, 2.1, 1.8, 0.9),
    status = c("active", NA, "inactive", "active"),
    condition = c("control", "treatment", "control", "treatment")
  )

  expect_warning(
    p1 <- test_data %>%
      heatmap(sample, gene, value) %>%
      annotation_tile(status),
    "tidyHeatmap says: You have NA/NaN values in your annotation data. These will be replaced with 'NA'."
  )
  expect_s4_class(p1, "InputHeatmap")

  # Grouping with NA values
  test_data_grouped <- test_data %>%
    mutate(group = c("A", "A", "B", "B")) %>%
    mutate(group = ifelse(row_number() == 2, NA, group))

  expect_warning(
    p2 <- test_data_grouped %>%
      group_by(group) %>%
      heatmap(sample, gene, value) %>%
      annotation_tile(condition),
    "tidyHeatmap says: You have NA/NaN values in your row grouping column. These will be replaced with 'NA'."
  )
  expect_s4_class(p2, "InputHeatmap")
})

# Numeric annotation NA/NaN handling is not robust yet, so we skip for now
# test_that("NA/NaN handling in numeric annotations", {
#   library(tidyHeatmap)
#   library(dplyr)
#   test_data_numeric <- tibble::tibble(
#     sample = c("s1", "s2", "s3", "s4"),
#     gene = c("g1", "g1", "g1", "g1"),
#     value = c(1.5, 2.1, 1.8, 0.9),
#     score = c(1.2, NA, 0.8, 1.5)
#   )
#   expect_warning(
#     p3 <- test_data_numeric %>%
#       heatmap(sample, gene, value) %>%
#       annotation_numeric(score),
#     "tidyHeatmap says: You have NA/NaN values in your annotation data. These will be replaced with 'NA'."
#   )
#   expect_s4_class(p3, "InputHeatmap")
# })

test_that("NA values in factor, logical and numeric annotations and groups", {
  df <- tibble::tibble(
    sample = c("s1", "s2", "s3", "s4"),
    gene = "g1",
    value = c(1.5, 2.1, 1.8, 0.9),
    status = factor(c("low", NA, "high", "low"), levels = c("low", "high")),
    flag = c(TRUE, NA, FALSE, TRUE),
    score = c(1, NA, 3, 4),
    cluster = c(10, NA, 2, 10)
  )
  hm <- heatmap(df, sample, gene, value)

  status_labelled <- factor(c("low", "NA", "high", "low"), levels = c("low", "high", "NA"))
  expect_warning(p <- annotation_tile(hm, status), "NA/NaN values in your annotation data")
  expect_equal(p@left_annotation$data[[1]], status_labelled)
  expect_s4_class(as_ComplexHeatmap(p), "Heatmap")

  # The missing values can already be a level
  hm_level <- heatmap(dplyr::mutate(df, status = addNA(status)), sample, gene, value)
  expect_warning(p <- annotation_tile(hm_level, status), "NA/NaN values in your annotation data")
  expect_equal(p@left_annotation$data[[1]], status_labelled)

  expect_warning(p <- annotation_tile(hm, flag), "NA/NaN values in your annotation data")
  expect_equal(p@left_annotation$data[[1]], c("TRUE", "NA", "FALSE", "TRUE"))

  p <- annotation_tile(hm, score)
  expect_equal(p@left_annotation$data[[1]], c(1, NA, 3, 4))
  expect_s4_class(as_ComplexHeatmap(p), "Heatmap")
  expect_s4_class(as_ComplexHeatmap(annotation_bar(hm, score)), "Heatmap")

  groups <- function(p) levels(as_ComplexHeatmap(p)@matrix_param$row_split[[1]])
  expect_warning(
    p <- heatmap(dplyr::group_by(df, status), sample, gene, value),
    "NA/NaN values in your row grouping column"
  )
  expect_equal(groups(p), c("low", "high", "NA"))
  expect_warning(
    p <- heatmap(dplyr::group_by(df, cluster), sample, gene, value),
    "NA/NaN values in your row grouping column"
  )
  expect_equal(groups(p), c("2", "10", "NA"))
})
