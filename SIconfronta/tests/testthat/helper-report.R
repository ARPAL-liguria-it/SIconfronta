aims <- c("2samples", "2samples_par", "1sample_mu", "1sample_sigma", "2values_unc")

# The results are calculated and saved by the modules of the app,
# "analytes" is the order in which they are saved
app_params <- function(aim, analytes = NULL, data = NULL, udm = "mg/L",
                       label = "riferimento") {
  if (is.null(data)) {
    filename <- switch(aim, "2samples" = "raw_2samples.csv",
                       "2values_unc" = "raw_2values_unc.csv", "raw_1sample.csv")
    data <- csvimport(system.file("extdata", filename, package = "SIconfronta"))
  }
  names(data) <- c("analita", "gruppo", "valore", "unc")[seq_along(data)]
  parlist <- unique(as.character(data$analita))
  if (is.null(analytes)) analytes <- parlist

  r <- shiny::reactiveValues(
    aim01 = shiny::reactiveValues(aim = aim, version = "v0.0.0"),
    loadfile02 = shiny::reactiveValues(
      data = data, parvar = "analita", groupvar = "gruppo",
      responsevar = "valore",
      uncertaintyvar = if (aim == "2values_unc") "unc",
      parlist = factor(parlist, levels = parlist)
    )
  )

  results <- NULL
  shiny::testServer(mod_compare03_server, args = list(r = r), {
    session$flushReact()
    set <- function(...) {
      values <- list(...)
      names(values) <- paste0(aim, "-", names(values))
      do.call(session$setInputs, values)
    }
    click <- 0
    for (i in analytes) {
      click <- click + 1
      session$setInputs(parameter = i)
      set(udm = udm, significance = "0.95", alternative = "different")
      if (aim %in% c("2samples_par", "1sample_mu", "1sample_sigma")) {
        average <- mean(data$valore[data$analita == i])
        set(label = label, mean = average * 1.1, sd = average / 10, n = 10)
        set(submit = click)
      }
      session$setInputs(save = click)
    }
    results <<- shiny::isolate(
      lapply(shiny::reactiveValuesToList(r), shiny::reactiveValuesToList)
    )
  })

  results$report04 <- list(
    testmode = TRUE,
    expaim = "scopo", method = "metodo", samples = "campioni",
    workers = "operatori", instrument = "strumento",
    description = "descrizione", discussion = "discussione",
    content = c("normality", "ttest", "ftest"),
    # fixed values: the test must not depend on the machine
    info = list(platform = list(version = "R version",
                                path = "C:\\Users\\ANDREA~1\\temp_1"))
  )
  results
}

# The template is filled with the results: Quarto is not needed
knit_template <- function(params, format) {
  workdir <- tempfile("report")
  dir.create(workdir)
  on.exit(unlink(workdir, recursive = TRUE), add = TRUE)

  knit_report(workdir, params, format) |>
    readLines(encoding = "UTF-8")
}

# On the CI server Quarto must be available: the tests can't be skipped
skip_without_quarto <- function() {
  if (!identical(Sys.getenv("CI"), "true")) {
    testthat::skip_if(Sys.which("quarto") == "" && Sys.getenv("QUARTO_PATH") == "",
                      "Quarto is not available")
  }
}
