# Unit tests for .createCorrelationPlot
test_that(".createCorrelationPlot creates plot object", {
  testData <- data.table(
    x = c(1, 2, 3, 4, 5),
    y = c(2, 4, 6, 8, 10)
  )

  result <- .createCorrelationPlot(testData, "y", "x", 0.95)

  expect_s3_class(result, "ggplot")
  expect_equal(result$labels$y, "y")
  expect_equal(result$labels$x, "x")
})

# Unit tests for .createKruskalPlot
test_that(".createKruskalPlot creates plot object", {
  testData <- data.table(
    x = factor(rep(c("A", "B"), 10)),
    y = c(1:10, 11:20)
  )

  result <- .createKruskalPlot(testData, "y", "x", 0.05)

  expect_s3_class(result, "ggplot")
  expect_equal(result$labels$y, "y")
  expect_equal(result$labels$x, "x")
})

# Unit tests for .analyzeLabelCorrelations
test_that(".analyzeLabelCorrelations returns correct structure", {
  mergedData <- data.table(
    param1 = c(1, 2, 3, 4, 5, 6, 7, 8, 9, 10),
    popCol1 = c(1.1, 2.1, 3.1, 4.1, 5.1, 6.1, 7.1, 8.1, 9.1, 10.1)
  )

  result <- .analyzeLabelCorrelations(
    mergedData = mergedData,
    label = "param1",
    corCut = 0.5,
    method = "spearman",
    columnVector = c("popCol1")
  )

  expect_type(result, "list")
  expect_true("plotList" %in% names(result))
  expect_true("maxCorrelation" %in% names(result))
  expect_true(is.numeric(result$maxCorrelation))
})

# Unit tests for .analyzeLabelKruskal
test_that(".analyzeLabelKruskal returns correct structure", {
  mergedData <- data.table(
    param1 = c(1, 2, 3, 4, 5, 1, 2, 3, 4, 5),
    popCol1 = factor(rep(c("A", "B"), 5))
  )

  result <- .analyzeLabelKruskal(
    mergedData = mergedData,
    label = "param1",
    pValueCut = 0.1,
    columnVector = c("popCol1")
  )

  expect_type(result, "list")
  expect_true("plotList" %in% names(result))
  expect_true("minPvalue" %in% names(result))
  expect_true(is.numeric(result$minPvalue))
})

# Unit tests for .excludeIdenticalFactors
test_that(".excludeIdenticalFactors handles single factor", {
  dtPop <- data.table(
    factor1 = factor(rep(c("A", "B"), 5)),
    numeric1 = rnorm(10)
  )

  result <- .excludeIdenticalFactors(dtPop)

  expect_s3_class(result, "data.table")
})

test_that(".excludeIdenticalFactors preserves numeric columns", {
  dtPop <- data.table(
    numeric1 = rnorm(10),
    numeric2 = rnorm(10),
    factor1 = factor(rep(c("A", "B"), 5))
  )

  result <- .excludeIdenticalFactors(dtPop)

  expect_true("numeric1" %in% names(result))
  expect_true("numeric2" %in% names(result))
})
