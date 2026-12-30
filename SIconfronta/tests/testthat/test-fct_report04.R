docx_content <- function(file) {
  exdir <- tempfile("docx")
  utils::unzip(file, exdir = exdir)
  text <- file.path(exdir, "word", "document.xml") |>
    readLines(encoding = "UTF-8", warn = FALSE) |>
    paste(collapse = "")
  list(text = gsub("<[^>]+>", "", text),
       media = list.files(file.path(exdir, "word", "media")))
}

test_that("the text provided by the user is not interpreted", {
  expect_equal(escape_markdown("a_b @c {{< x >}} $5"),
               "a\\_b \\@c \\{\\{\\< x \\>\\}\\} \\$5")
  expect_equal(escape_markdown("```{=typst}"), "\\`\\`\\`\\{\\=typst\\}")
  expect_equal(escape_markdown("C:\\temp"), "C\\:\\\\temp")
  # accented letters and symbols are preserved
  expect_equal(escape_markdown("perch\u00E9 5 \u00B5L"), "perch\u00E9 5 \u00B5L")
  # line breaks and paragraphs are preserved
  expect_equal(escape_markdown(" a\r\n    b\n\n\nc "), "a\\\nb\n\nc")
  expect_equal(escape_markdown(NULL), "")
  expect_equal(escape_markdown(c("x", NA)), c("x", ""))
})

test_that("tables have an identifier and a caption", {
  mytable <- report_table(data.frame("| a_b |" = "x|y", n = 1.5, check.names = FALSE),
                          "id", "My caption.", widths = c(20, 80))
  expect_match(mytable, "::: {#tbl-id}", fixed = TRUE)
  expect_match(mytable, "\n: My caption.\n", fixed = TRUE)
  expect_match(mytable, paste0("|:", strrep("-", 20), "|:", strrep("-", 80), "|"),
               fixed = TRUE)
  expect_match(mytable, "&#124; a\\_b &#124;", fixed = TRUE)
  expect_match(mytable, "x&#124;y", fixed = TRUE)
  expect_no_match(mytable, "\\&#124;", fixed = TRUE)
})

test_that("only the saved results are reported, by the order of the file", {
  params <- list(loadfile02 = list(parlist = factor(c("Z", "B", "A"))),
                 compare03 = list(myparameter = "A", saved_flag = 1,
                                   A = list(saved = TRUE), B = list(saved = FALSE),
                                   Z = list(saved = TRUE)))
  expect_named(report_results(params), c("Z", "A"))
})

test_that("captions and titles depend on the option", {
  expect_match(report_summary_caption("2samples", "Pb"), "due gruppi")
  expect_no_match(report_summary_caption("1sample_mu", "Pb"), "due gruppi")
  expect_match(report_plot_caption("1sample_sigma", "a_b"), "a\\_b", fixed = TRUE)
  expect_match(report_plot_caption("1sample_sigma", "a"), "$2 \\sigma$", fixed = TRUE)
  expect_match(report_test_titles("2samples")$ttest, "Welch")
  expect_match(report_test_titles("1sample_mu")$ttest, "(t-test)", fixed = TRUE)
  expect_match(report_test_titles("2values_unc")$ttest, "$E_n$", fixed = TRUE)
  expect_match(report_test_titles("1sample_sigma")$ftest, "$\\chi^2$", fixed = TRUE)
  for (aim in aims) {
    expect_length(report_plot_caption(aim, "Pb"), 1)
    expect_length(report_summary_caption(aim, "Pb"), 1)
  }
})

test_that("the report has the calculated results and a plot for each analyte", {
  for (aim in aims) {
    params <- app_params(aim)
    analytes <- as.character(params$loadfile02$parlist)
    for (format in c("pdf", "docx")) {
      report <- knit_template(params, format) |> paste(collapse = "\n")
      info <- paste(aim, format)

      for (i in c("plot-1.png", "plot-2.png", paste("#", analytes))) {
        expect_true(grepl(i, report, fixed = TRUE), info = info)
      }
      expect_false(grepl("textendash|Error", report), info = info)
      expect_equal(grepl("liberamente modificabile", report), format == "docx",
                   info = info)
      # sections without results are not printed
      expect_equal(grepl("Shapiro-Wilk", report), aim != "2values_unc", info = info)
      expect_equal(grepl("## Test per la differenza", report), aim != "1sample_sigma",
                   info = info)
      expect_equal(grepl("## Test per il rapporto", report),
                   aim %in% c("2samples", "2samples_par", "1sample_sigma"), info = info)
    }
  }
})

test_that("the report has the same values shown by the app", {
  # results of ISO 2854 and of Box, Hunter & Hunter, see the help pages
  report <- knit_template(app_params("2samples"), "pdf")
  expect_true(any(grepl("= 1.693 mg/L, -7.506 \u2013 10.89 mg/L", report, fixed = TRUE)))
  expect_true(any(grepl("sperimentale = 0.4313", report, fixed = TRUE)))
  expect_true(any(grepl("$\\Rightarrow$", report, fixed = TRUE)))
})

test_that("only the selected tests are included", {
  params <- app_params("2samples")
  params$report04$content <- "ftest"
  report <- knit_template(params, "pdf")
  expect_false(any(grepl("Shapiro|t-test", report)))
  expect_true(any(grepl("Fisher", report)))
})

test_that("the pdf and docx files are created with their plots", {
  skip_on_cran()
  skip_without_quarto()

  for (aim in aims) {
    params <- app_params(aim)
    # it must not be possible to run code or to stop the rendering
    params$report04$description <- paste0(
      "5 $ @x #y {{< meta title >}}\n```{=typst}\n#panic()\n```\n---\na: b\n---"
    )

    pdf <- tempfile(fileext = ".pdf")
    render_report(pdf, params, "pdf")
    expect_equal(rawToChar(readBin(pdf, "raw", 4)), "%PDF", info = aim)

    docx <- tempfile(fileext = ".docx")
    render_report(docx, params, "docx")
    content <- docx_content(docx)
    expect_length(content$media, 2)
    expect_match(content$text, "#panic()", fixed = TRUE)
    expect_match(content$text, "typst 0.", fixed = TRUE)
    if (aim == "2samples") {
      expect_match(content$text, "-7.506 \u2013 10.89 mg/L", fixed = TRUE)
    }
  }
})

test_that("the app creates both files", {
  skip_on_cran()
  skip_without_quarto()

  params <- app_params("2values_unc")
  r <- do.call(reactiveValues, lapply(params, \(x) do.call(reactiveValues, x)))

  testServer(mod_report04_server, args = list(r = r), {
    session$setInputs(expaim = "scopo", content = "ttest")
    expect_equal(rawToChar(readBin(output$makereport, "raw", 4)), "%PDF")
    expect_equal(rawToChar(readBin(output$getword, "raw", 2)), "PK")
  })
})

test_that("a missing Quarto is reported", {
  old <- Sys.getenv("QUARTO_PATH", unset = NA)
  on.exit(if (is.na(old)) Sys.unsetenv("QUARTO_PATH") else Sys.setenv(QUARTO_PATH = old))
  Sys.setenv(QUARTO_PATH = "/not/existing/quarto")

  expect_error(render_report(tempfile(), list(), "pdf"), "Quarto non")
})
