#' Escape a text for a markdown document
#'
#' @description The text provided by the user is printed as it is. Markdown,
#'  Quarto shortcodes and raw Typst code are not interpreted, whereas line
#'  breaks and paragraphs are preserved.
#'
#' @param x a character vector.
#'
#' @return a character vector of the same length of \code{x}. Missing values and
#'  \code{NULL} are returned as an empty text.
#'
#' @noRd
escape_markdown <- function(x) {
  if (is.null(x)) return("")

  x <- as.character(x)
  x[is.na(x)] <- ""

  x |>
    (\(x) gsub("\r\n?", "\n", x))() |>
    (\(x) gsub("([!-/:-@\\[-`{-~])", "\\\\\\1", x, perl = TRUE))() |>
    (\(x) gsub("\n[ \t]+", "\n", x, perl = TRUE))() |>
    (\(x) gsub("^\\s+|\\s+$", "", x, perl = TRUE))() |>
    (\(x) gsub("\n{2,}", "\n\n", x, perl = TRUE))() |>
    (\(x) gsub("(?<!\n)\n(?!\n)", "\\\\\n", x, perl = TRUE))()
}

#' Markdown table with a numbered caption
#'
#' @param data a data.frame.
#' @param id a character value with the identifier of the table.
#' @param caption a character value with the caption. Markdown is interpreted.
#' @param widths an optional numeric vector with the relative column widths.
#'
#' @return a character value.
#'
#' @noRd
#' @importFrom knitr kable
report_table <- function(data, id, caption, widths = NULL) {
  # the pipes are already escaped by kable
  escape_cell <- function(x) gsub("\\|", "|", escape_markdown(x), fixed = TRUE)

  data <- as.data.frame(data)
  align <- ifelse(vapply(data, is.numeric, logical(1)), "r", "l")
  is_text <- !vapply(data, is.numeric, logical(1))
  data[is_text] <- lapply(data[is_text], escape_cell)

  mytable <- knitr::kable(data,
                          format = "pipe",
                          align = unname(align),
                          row.names = FALSE,
                          col.names = escape_cell(names(data)))

  if (!is.null(widths)) {
    # the relative widths are given by the number of dashes
    mytable[2] <- paste0("|:", strrep("-", widths), collapse = "") |>
      paste0("|")
  }

  paste0("\n\n::: {#tbl-", id, "}\n\n",
         paste(mytable, collapse = "\n"),
         "\n\n: ", caption, "\n\n:::\n\n")
}

#' Results to be included in the report
#'
#' @description Analytes that were selected but not saved are left out.
#'  The analytes are arranged by the order of the data file.
#'
#' @param params a list with the content of the \code{r} reactiveValues.
#'
#' @return a named list with the saved results.
#'
#' @noRd
report_results <- function(params) {
  results <- params$compare03
  results <- results[names(results) %notin% c("myparameter", "saved_flag")]
  results <- Filter(function(x) isTRUE(x$saved), results)

  results[order(match(names(results), as.character(params$loadfile02$parlist)))]
}

#' Caption for the plot of an analyte
#'
#' @param aim a character value, one of "2samples", "2samples_par",
#'  "1sample_mu", "1sample_sigma" or "2values_unc".
#' @param analyte a character value with the name of the analyte.
#'
#' @return a character value.
#'
#' @noRd
report_plot_caption <- function(aim, analyte) {
  caption <- switch(
    aim,
    "2samples" = ,
    "2samples_par" = "Boxplot dei valori misurati per l'analita %s.",
    "1sample_mu" = paste("Confronto tra il boxplot dei valori misurati e il",
                         "relativo valore di riferimento per l'analita %s."),
    "1sample_sigma" = paste("Confronto tra il boxplot dei valori misurati per",
                            "l'analita %s e il valore di riferimento di",
                            "dispersione, espresso come $2 \\sigma$."),
    "2values_unc" = paste("Confronto tra i valori misurati per l'analita %s. Le",
                          "barre di errore rappresentano le incertezze estese.")
  )

  sprintf(caption, escape_markdown(analyte))
}

#' Caption for the table with the summary of an analyte
#'
#' @inheritParams report_plot_caption
#'
#' @return a character value.
#'
#' @noRd
report_summary_caption <- function(aim, analyte) {
  caption <- switch(
    aim,
    "2samples" = ,
    "2samples_par" = "Statistiche di base per i due gruppi dell'analita %s.",
    "1sample_mu" = ,
    "1sample_sigma" = "Statistiche di base per l'analita %s.",
    "2values_unc" = "Riepilogo dei due valori per l'analita %s."
  )

  sprintf(caption, escape_markdown(analyte))
}

#' Titles of the sections with the results of the tests
#'
#' @inheritParams report_plot_caption
#'
#' @return a named list of character values.
#'
#' @noRd
report_test_titles <- function(aim) {
  list(
    ttest = switch(
      aim,
      "1sample_mu" = "Test per la differenza tra medie (t-test)",
      "2values_unc" = "Test per la differenza tra valori ($E_n$)",
      "Test per la differenza tra medie (t-test, Welch)"
    ),
    ftest = switch(
      aim,
      "1sample_sigma" = "Test per il rapporto tra varianze ($\\chi^2$)",
      "Test per il rapporto tra varianze (Fisher)"
    )
  )
}

#' Path of the Quarto executable
#'
#' @return a character value. An error is raised if Quarto is not available.
#'
#' @noRd
quarto_path <- function() {
  path <- Sys.getenv("QUARTO_PATH", unset = Sys.which("quarto"))

  if (!nzchar(path) || !file.exists(path)) {
    stop("Quarto non \u00E8 installato o non \u00E8 stato trovato.", call. = FALSE)
  }

  unname(path)
}

#' Information on the running session
#'
#' @description Only base R is used: {sessioninfo} also starts Quarto, with a
#'  command that fails on Windows.
#'
#' @return a named list of character values.
#'
#' @noRd
#' @importFrom utils sessionInfo
session_platform <- function() {
  list(
    version = R.version.string,
    os = utils::sessionInfo()$running,
    system = R.version$system,
    ui = .Platform$GUI,
    language = Sys.getenv("LANGUAGE", "(EN)"),
    collate = Sys.getlocale("LC_COLLATE"),
    ctype = Sys.getlocale("LC_CTYPE"),
    tz = Sys.timezone(),
    date = format(Sys.Date())
  )
}

#' Version of Quarto and of the included Typst
#'
#' @return a character value.
#'
#' @noRd
quarto_version <- function() {
  version <- function(...) {
    processx::run(quarto_path(), c(...), stderr_to_stdout = TRUE)$stdout |>
      trimws()
  }

  sprintf("%s (%s)", version("--version"), version("typst", "--version"))
}

#' Rendering of the report
#'
#' @description The template is filled with the results by {knitr} and it is then
#'  converted by Quarto to pdf, by means of Typst, or to docx.
#'  The same template, and the same plots, are used for both formats.
#'
#' @param output the path of the file to be written.
#' @param params a list with the content of the \code{r} reactiveValues.
#' @param format a character value, either "pdf" or "docx".
#'
#' @return the path of the written file.
#'
#' @noRd
#' @importFrom knitr knit
#' @importFrom processx run
#' @importFrom ggplot2 ggsave
render_report <- function(output, params, format = c("pdf", "docx")) {
  format <- match.arg(format)
  quarto <- quarto_path()
  params$report04$info$platform$quarto <- quarto_version()

  workdir <- tempfile("report")
  dir.create(workdir)
  on.exit(unlink(workdir, recursive = TRUE), add = TRUE)

  knit_report(workdir, params, format)

  rendered <- paste0("report.", format)
  process <- processx::run(
    quarto,
    c("render", "report.md",
      "--to", ifelse(format == "pdf", "typst", "docx"),
      "--output", rendered),
    wd = workdir,
    error_on_status = FALSE,
    stderr_to_stdout = TRUE
  )

  result <- file.path(workdir, rendered)
  if (process$status != 0 || !file.exists(result)) {
    stop("Quarto non ha creato il report:\n", process$stdout, call. = FALSE)
  }

  if (!file.copy(result, output, overwrite = TRUE)) {
    stop("Non \u00E8 stato possibile salvare il report.", call. = FALSE)
  }

  invisible(output)
}

#' Fill the report template with the results
#'
#' @param workdir the folder where the markdown file, the plots and the logo are
#'  written.
#' @inheritParams render_report
#'
#' @return the path of the markdown file.
#'
#' @noRd
knit_report <- function(workdir, params, format) {
  file.copy(app_sys("report", "logo.svg"), workdir)

  results <- report_results(params)
  plots <- sprintf("plot-%d.png", seq_along(results))
  for (i in seq_along(results)) {
    ggplot2::ggsave(file.path(workdir, plots[i]), results[[i]]$boxplot,
                    width = 16, height = 10, units = "cm", dpi = 300)
  }

  # the template has access to the package functions and to these objects only
  envir <- list2env(list(params = params,
                         results = results,
                         plots = plots,
                         format = format),
                    parent = asNamespace("SIconfronta"))

  knitr::knit(app_sys("report", "report.qmd"),
              output = file.path(workdir, "report.md"),
              envir = envir,
              quiet = TRUE)
}
