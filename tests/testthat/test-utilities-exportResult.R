# Tests for exporting results
# Note: These are integration tests that require projectConfiguration setup

# Unit tests for alias management functions
test_that(".getAliasForSheetName returns short name as-is", {
  shortName <- "MySheet"
  result <- .getAliasForSheetName(shortName, dtAliases = NULL)

  expect_equal(result$actualName, shortName)
  expect_null(result$dtAliases)
  expect_false(result$isNew)
})

test_that(".getAliasForSheetName creates alias for long name", {
  longName <- paste(rep("A", 50), collapse = "")
  expect_gt(nchar(longName), 31)

  expect_warning(
    result <- .getAliasForSheetName(longName, dtAliases = NULL),
    "exceeds Excel limit"
  )

  expect_equal(result$actualName, "S001")
  expect_true(result$isNew)
  expect_equal(nrow(result$dtAliases), 1)
  expect_equal(result$dtAliases$longName, longName)
  expect_equal(result$dtAliases$alias, "S001")
})

test_that(".getAliasForSheetName reuses existing alias", {
  longName <- paste(rep("B", 40), collapse = "")
  dtAliases <- data.table::data.table(
    alias = "S001",
    longName = longName
  )

  result <- .getAliasForSheetName(longName, dtAliases)

  expect_equal(result$actualName, "S001")
  expect_false(result$isNew)
})

test_that(".getAliasForSheetName increments alias counter", {
  longName1 <- paste(rep("C", 40), collapse = "")
  longName2 <- paste(rep("D", 40), collapse = "")

  dtAliases <- data.table::data.table(
    alias = "S001",
    longName = longName1
  )

  expect_warning(
    result <- .getAliasForSheetName(longName2, dtAliases),
    "exceeds Excel limit"
  )
  expect_equal(result$actualName, "S002")
  expect_equal(nrow(result$dtAliases), 2)
})

test_that(".getAliasForSheetName returns alias for short name if already exists", {
  shortName <- "MySheetName"
  expect_lte(nchar(shortName), 31)

  dtAliases <- data.table::data.table(
    alias = "S001",
    longName = shortName
  )

  result <- .getAliasForSheetName(shortName, dtAliases)

  expect_equal(result$actualName, "S001")
  expect_false(result$isNew)
})

test_that(".validateAliasesSheet accepts valid sheet", {
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, "TestSheet")

  dtAliases <- data.table::data.table(
    alias = c("S001", "S002"),
    longName = c("LongName1", "LongName2")
  )

  expect_silent(.validateAliasesSheet(dtAliases, wb))
})

test_that(".validateAliasesSheet detects duplicate longNames", {
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, "TestSheet")

  dtAliases <- data.table::data.table(
    alias = c("S001", "S002"),
    longName = c("DuplicateName", "DuplicateName")
  )

  expect_error(
    .validateAliasesSheet(dtAliases, wb),
    "duplicate longName"
  )
})

test_that(".validateAliasesSheet detects missing columns", {
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, "TestSheet")

  dtAliases <- data.table::data.table(
    alias = "S001"
  )

  expect_error(
    .validateAliasesSheet(dtAliases, wb),
    "must have 'alias' and 'longName' columns"
  )
})

test_that(".validateAliasesSheet detects conflicts with existing sheets", {
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, "ExistingSheet")

  dtAliases <- data.table::data.table(
    alias = "S001",
    longName = "ExistingSheet"
  )

  expect_error(
    .validateAliasesSheet(dtAliases, wb),
    "conflict with existing sheets"
  )
})

test_that(".loadAliasesSheet returns NULL when sheet doesn't exist", {
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, "TestSheet")

  result <- .loadAliasesSheet(wb)

  expect_null(result)
})

test_that(".loadAliasesSheet loads existing aliases", {
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, ".aliases")

  dtAliases <- data.table::data.table(
    alias = c("S001", "S002"),
    longName = c("LongName1", "LongName2")
  )

  openxlsx::writeData(wb, sheet = ".aliases", x = dtAliases)

  result <- .loadAliasesSheet(wb)

  expect_contains(class(result), "data.table")
  expect_equal(nrow(result), 2)
  expect_equal(result$alias, c("S001", "S002"))
})

test_that(".saveAliasesSheet creates new sheet", {
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, "TestSheet")

  dtAliases <- data.table::data.table(
    alias = "S001",
    longName = "LongName"
  )

  wb <- .saveAliasesSheet(wb, dtAliases)

  expect_true(".aliases" %in% wb$sheet_names)
})

test_that(".saveAliasesSheet overwrites existing sheet", {
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, ".aliases")
  openxlsx::writeData(
    wb,
    sheet = ".aliases",
    x = data.table::data.table(old = "data")
  )

  dtAliases <- data.table::data.table(
    alias = "S001",
    longName = "LongName"
  )

  wb <- .saveAliasesSheet(wb, dtAliases)

  result <- .loadAliasesSheet(wb)
  expect_equal(names(result), c("alias", "longName"))
})

test_that(".resolveSheetName handles short names", {
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, "TestSheet")

  result <- .resolveSheetName(
    wb,
    sheetName = "MyRun",
    covariate = "Cov1",
    suffix = "global"
  )

  expect_equal(result$actualName, "MyRun_Cov1_global")
  expect_equal(result$fullName, "MyRun_Cov1_global")
})

test_that(".resolveSheetName creates aliases for long names", {
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, "TestSheet")

  expect_warning(
    result <- .resolveSheetName(
      wb,
      sheetName = paste(rep("A", 20), collapse = ""),
      covariate = paste(rep("B", 20), collapse = ""),
      suffix = "global"
    ),
    "exceeds Excel limit"
  )

  expect_equal(result$actualName, "S001")
  expect_gt(nchar(result$fullName), 31)
  expect_contains(class(result$dtAliases), "data.table")
})

test_that(".resolveSheetName handles empty parts", {
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, "TestSheet")

  result <- .resolveSheetName(
    wb,
    sheetName = "MyRun",
    covariate = "",
    suffix = "global"
  )

  expect_equal(result$actualName, "MyRun_global")
})

test_that(".addExportSheet handles empty data table", {
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, "TestSheet")

  dt <- data.table::data.table()

  result <- .addExportSheet(
    wb = wb,
    dt = dt,
    sheetName = "MyRun",
    covariate = "Cov1",
    overwrite = FALSE,
    suffix = "global"
  )

  expect_equal(result, wb)
})

test_that(".addExportSheet warns when sheet already exists", {
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, "MyRun_Cov1_global")

  dt <- data.table::data.table(
    "container Path" = "test",
    "parameter Name" = "param",
    value = 1.0,
    units = "unit"
  )

  expect_warning(
    .addExportSheet(
      wb = wb,
      dt = dt,
      sheetName = "MyRun",
      covariate = "Cov1",
      overwrite = FALSE,
      suffix = "global",
      toModelParameters = FALSE
    ),
    "already exists"
  )
})

test_that(".addExportSheet creates aliases for long sheet names", {
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, "Template_Variability")

  dt <- data.table::data.table(
    "container Path" = "test",
    "parameter Name" = "param",
    "parameter Group" = "group",
    distribution = "norm",
    p1_type = "mean",
    p1_value = 1.0,
    units = "unit"
  )

  skip_if_not_installed("ospsuite.reportingframework")

  longSheetName <- paste(rep("A", 15), collapse = "")
  longCovariate <- paste(rep("B", 15), collapse = "")

  expect_warning(
    wb <- .addExportSheet(
      wb = wb,
      dt = dt,
      sheetName = longSheetName,
      covariate = longCovariate,
      overwrite = FALSE,
      suffix = "global",
      toModelParameters = FALSE
    ),
    "exceeds Excel limit"
  )

  expect_true(".aliases" %in% wb$sheet_names)
})

