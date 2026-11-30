test_that("configuration template keeps dropdown lists in the hidden validity sheet", {
  template <- system.file(
    "templates", "BMLMConfiguration.xlsx",
    package = "ospsuite.bmlm", mustWork = TRUE
  )
  workbook <- openxlsx::loadWorkbook(template)
  saved <- tempfile(fileext = ".xlsx")
  on.exit(unlink(saved))
  openxlsx::saveWorkbook(workbook, saved, overwrite = TRUE)

  expectedRanges <- c(
    validity_covariateValues = "A2:A99",
    validity_distributionValues = "B2:B99",
    validity_priorDistributionValues = "B2:B22",
    validity_truncatedDistributionValues = "B3:B99",
    validity_errorModelValues = "C2:C9",
    validity_parameterValueModeValues = "D2:D19",
    validity_parameterTypeValues = "E2:E3",
    validity_scalingValues = "F2:F3",
    validity_zeroOneValues = "G2:G3",
    validity_oneZeroValues = "H2:H3"
  )
  expectedRules <- list(
    ParameterDefinition = c(
      "B3:B1002" = "validity_parameterTypeValues",
      "I3:I1002" = "validity_scalingValues",
      "D1 D3:D1002" = "validity_covariateValues",
      "C3:C1002" = "validity_distributionValues",
      "J3:J1002" = "validity_zeroOneValues"
    ),
    ModelError = c("B3:B1002" = "validity_errorModelValues"),
    Prior = c(
      "L3:L1002" = "validity_scalingValues",
      "J3:J1002" = "validity_oneZeroValues",
      "B3:B1002" = "validity_parameterValueModeValues",
      "M3:M1002" = "validity_priorDistributionValues",
      "I3:I1002" = "validity_truncatedDistributionValues"
    ),
    IndividualStartValues = c(
      "H3:H1002" = "validity_scalingValues",
      "C1" = "validity_covariateValues"
    )
  )

  for (wb in list(workbook, openxlsx::loadWorkbook(saved))) {
    expect_equal(openxlsx::sheetVisibility(wb)[match("_Validity", names(wb))], "hidden")
    regions <- openxlsx::getNamedRegions(wb)
    expect_equal(as.character(regions), names(expectedRanges))
    expect_equal(attr(regions, "sheet"), rep("_Validity", length(expectedRanges)))
    expect_equal(attr(regions, "position"), unname(expectedRanges))

    for (sheet in names(expectedRules)) {
      rules <- wb$worksheets[[match(sheet, names(wb))]]$dataValidations
      for (target in names(expectedRules[[sheet]])) {
        rule <- rules[grepl(paste0('sqref="', target, '"'), rules, fixed = TRUE)]
        expect_length(rule, 1)
        expect_true(grepl(
          paste0("<formula1>", expectedRules[[sheet]][[target]], "</formula1>"),
          rule, fixed = TRUE
        ))
      }
    }

    values <- openxlsx::read.xlsx(
      wb, sheet = "_Validity", cols = 2:8, rows = 2:3,
      colNames = FALSE
    )
    expect_equal(unname(as.list(values)), list(
      c("flat", "unif"), c("proportional", "absolute"),
      c("global", "hyperParameter"), c("global", "individual"),
      c("Linear", "Log"), c("0", "1"), c("1", "0")
    ))
  }
})
