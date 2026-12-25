tax_form_layout <- function(tax_year) {
  if (length(tax_year) != 1L || is.na(tax_year) ||
      !tax_year %in% 2021:2025) {
    stop("Unsupported tax year: ", tax_year,
         ". PDF templates are supported for 2021 through 2025.", call.=FALSE)
  }
  list(
    f8949=paste0("forms/", tax_year, "/f8949.pdf"),
    f1040sd=paste0("forms/", tax_year, "/f1040sd.pdf"),
    f1040s1=paste0("forms/", tax_year, "/f1040s1.pdf"),
    s1_offset=if (tax_year == 2021) 0L else 5L,
    rows=if (tax_year == 2025) 11L else 14L,
    first_row=if (tax_year == 2025) 9L else 6L,
    page_offset=if (tax_year == 2025) 101L else 122L,
    checkbox=if (tax_year == 2025) 8L else 5L,
    checkbox_value=if (tax_year == 2025) "6" else "3",
    totals=if (tax_year == 2025) c(97L, 98L, 100L, 101L) else
      c(118L, 119L, 121L, 122L)
  )
}

validate_2025_tax_fields <- function(f8949_fields, f1040sd_fields, f1040s1_fields) {
  check_fields <- function(fields, expected, form) {
    for (index in names(expected)) {
      i <- as.integer(index)
      if (length(fields) < i || !identical(fields[[i]]$name, expected[[index]])) {
        stop("Unexpected field ", index, " in 2025 ", form,
             "; verify the PDF template before generating forms.", call.=FALSE)
      }
    }
  }
  check_button <- function(fields, index, value, form) {
    field <- fields[[index]]
    if (!identical(field$type, "Button") ||
        !value %in% levels(field$value)) {
      stop("Unexpected checkbox ", index, " in 2025 ", form,
           "; verify the PDF template before generating forms.", call.=FALSE)
    }
  }

  expected_8949 <- character()
  for (page in 1:2) {
    offset <- (page - 1L) * 101L
    prefix <- paste0("topmostSubform[0].Page", page, "[0].")
    expected_8949[as.character(offset + 1:2)] <-
      paste0(prefix, sprintf("f%d_%02d[0]", page, 1:2))
    expected_8949[as.character(offset + 8L)] <-
      paste0(prefix, "c", page, "_1[5]")
    for (row in 1:11) {
      indices <- offset + 9L + (row - 1L) * 8L + 0:7
      expected_8949[as.character(indices)] <- paste0(
        prefix, "Table_Line1_Part", page, "[0].Row", row, "[0].",
        sprintf("f%d_%02d[0]", page, 3L + (row - 1L) * 8L + 0:7)
      )
    }
    expected_8949[as.character(offset + c(97L, 98L, 100L, 101L))] <-
      paste0(prefix, sprintf("f%d_%02d[0]", page, c(91L, 92L, 94L, 95L)))
  }
  check_fields(f8949_fields, expected_8949, "Form 8949")
  check_button(f8949_fields, 8L, "6", "Form 8949")
  check_button(f8949_fields, 109L, "6", "Form 8949")

  prefix <- "topmostSubform[0]."
  expected_sd <- c(
    "1"="Page1[0].f1_1[0]", "2"="Page1[0].f1_2[0]",
    "4"="Page1[0].c1_1[1]",
    "17"="Page1[0].Table_PartI[0].Row3[0].f1_15[0]",
    "18"="Page1[0].Table_PartI[0].Row3[0].f1_16[0]",
    "19"="Page1[0].Table_PartI[0].Row3[0].f1_17[0]",
    "20"="Page1[0].Table_PartI[0].Row3[0].f1_18[0]",
    "24"="Page1[0].f1_22[0]",
    "37"="Page1[0].Table_PartII[0].Row10[0].f1_35[0]",
    "38"="Page1[0].Table_PartII[0].Row10[0].f1_36[0]",
    "39"="Page1[0].Table_PartII[0].Row10[0].f1_37[0]",
    "40"="Page1[0].Table_PartII[0].Row10[0].f1_38[0]",
    "45"="Page1[0].f1_43[0]", "46"="Page2[0].f2_1[0]",
    "48"="Page2[0].c2_1[1]", "55"="Page2[0].c2_3[1]"
  )
  check_fields(f1040sd_fields, setNames(paste0(prefix, expected_sd), names(expected_sd)),
               "Schedule D")
  for (index in c(4L, 48L, 55L)) {
    check_button(f1040sd_fields, index, "2", "Schedule D")
  }
  expected_s1 <- c("1"=1L, "2"=2L, "37"=34L, "40"=37L, "41"=38L)
  check_fields(f1040s1_fields,
               setNames(paste0(prefix, "Page1[0].",
                               sprintf("f1_%02d[0]", expected_s1)),
                        names(expected_s1)), "Schedule 1")
}
