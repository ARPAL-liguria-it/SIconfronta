# Defects of v1.2.0 fixed in v1.3.0 together with the new report

test_that("the session information is complete and it does not run Quarto", {
  expect_silent(platform <- session_platform())
  expect_true(all(lengths(platform) == 1))
  expect_true(all(nzchar(unlist(platform))))
  expect_equal(platform$version, R.version.string)

  r <- shiny::reactiveValues(compare03 = shiny::reactiveValues())
  expect_no_warning(
    shiny::testServer(mod_report04_server, args = list(r = r), {
      expect_equal(r$report04$info$platform$version, R.version.string)
    })
  )
})

test_that("the results are not direct children of a card, which would split the text", {
  uis <- list(mod_compare031_2samples_output_ui("x"),
              mod_compare032_2samples_par_output_ui("x"),
              mod_compare033_1sample_mu_output_ui("x"),
              mod_compare034_1sample_sigma_output_ui("x"),
              mod_compare035_2values_unc_output_ui("x"))

  for (ui in uis) {
    html <- gsub("\\s+", " ", as.character(ui))
    outputs <- gregexpr("<div [^>]*shiny-html-output", html)[[1]]
    wrapped <- gregexpr("<div> <div [^>]*shiny-html-output", html)[[1]]
    expect_gt(outputs[1], 0)
    expect_length(wrapped, length(outputs))
    expect_gt(wrapped[1], 0)
  }
})

test_that("the legend of the report plots does not depend on the removed points", {
  # no Rplots.pdf in the folder of the tests
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  # colours of the points in the legend
  legend_colours <- function(plot) {
    grobs <- ggplot2::ggplotGrob(plot)
    find_points <- function(x) {
      if (inherits(x, "points")) return(list(x$gp$col))
      children <- if (inherits(x, "gtable")) x$grobs else x$children
      unlist(lapply(children, find_points), recursive = FALSE)
    }
    legend <- grobs$grobs[grepl("guide-box", grobs$layout$name)]
    unlist(lapply(legend, find_points))
  }

  mydata <- data.table::data.table(gruppo = factor(rep(c("a", "b"), each = 6)),
                                   valore = c(10, 10.2, 9.9, 10.1, 10, 10.3) + 0:11 / 20)
  onegroup <- droplevels(mydata[1:6, ])
  par2 <- data.frame(index = c("mean", "sd", "n"), a = c(10, 0.1, 6), b = c(10, 0.1, 6))
  for (removed in c("no", "s\u00EC")) {
    mydata$rimosso <- c(removed, rep("no", 11))
    onegroup$rimosso <- mydata$rimosso[1:6]
    plots <- list(
      ggboxplot_2samples(mydata, "gruppo", "valore", "mg/L"),
      ggboxplot_2samples_par(onegroup, "gruppo", "valore", "mg/L", "b", par2),
      ggboxplot_1sample_mu(onegroup, "gruppo", "valore", "rif", 10, "mg/L"),
      ggboxplot_1sample_sigma(onegroup, "gruppo", "valore", "rif", 0.1, "mg/L")
    )
    for (i in seq_along(plots)) {
      expect_equal(unname(legend_colours(plots[[i]])), c("#999999FF", "#000000FF"),
                   info = paste(removed, i))
    }
  }
})

test_that("only tables can be split between pages of the pdf report", {
  report <- knit_template(app_params("2samples"), "pdf")
  rules <- grep("breakable: true", report, value = TRUE)
  expect_length(rules, 1)
  expect_match(rules, 'figure.where(kind: "quarto-float-tbl")', fixed = TRUE)
})

test_that("the analytes follow the order of the file, not the alphabetical one", {
  analytes <- c("zinco", "boro", "Arsenico", "nichel")
  csv <- tempfile(fileext = ".csv")
  data.frame(analita = rep(analytes, 6), gruppo = "a", valore = 1:24 / 10) |>
    write.csv2(csv, row.names = FALSE, quote = FALSE)

  r <- shiny::reactiveValues(aim01 = shiny::reactiveValues(aim = "1sample_mu"))
  shiny::testServer(mod_loadfile02_server, args = list(r = r), {
    session$setInputs(file = list(name = "x.csv", datapath = csv))
    session$setInputs(parvar = "analita", groupvar = "gruppo", responsevar = "valore")
    # the levels are used for the menu
    expect_equal(levels(parlist()), analytes)
    expect_equal(as.character(parlist()), analytes)
  })

  # neither on the order of saving
  params <- app_params("1sample_mu", rev(analytes), csvimport(csv))
  headings <- grep("^# +(zinco|boro|Arsenico|nichel)", knit_template(params, "pdf"),
                   value = TRUE)
  expect_equal(trimws(sub("^# +", "", headings)), analytes)
})

test_that("names provided by the user are printed as they are", {
  expect_equal(htmltormarkdown("<b>Gruppo _a_*b*:</b> x<5</br>"),
               "**Gruppo \\_a\\_\\*b\\*:** x\\<5  \n ")
  expect_equal(htmltormarkdown("E<sub>n</sub> 1--2 ... \u03C7<sup>2</sup>"),
               "$E_n$ 1-\\-2 .\\.\\. $\\chi^2$")
  expect_true(is.na(htmltormarkdown(NA)))

  skip_on_cran()
  skip_without_quarto()
  names <- c("lab_1_a", "*lab* $2$ <x> @y")
  data <- data.table::data.table(analita = factor("P_tot_[mg]"),
                                 gruppo = factor(rep(names, each = 6), levels = names),
                                 valore = c(1:6, 2:7) / 3)
  file <- tempfile(fileext = ".docx")
  render_report(file, app_params("2samples", data = data, udm = "mg_P/L^2"), "docx")
  exdir <- tempfile("docx")
  utils::unzip(file, "word/document.xml", exdir = exdir)
  text <- readLines(file.path(exdir, "word", "document.xml"), encoding = "UTF-8", warn = FALSE) |>
    paste(collapse = "")
  text <- gsub("&lt;", "<", gsub("<[^>]+>", "", text), fixed = TRUE)
  text <- gsub("&gt;", ">", text, fixed = TRUE)
  for (i in c("media di lab_1_a", names[2], "P_tot_[mg]", "mg_P/L^2")) {
    expect_true(grepl(i, text, fixed = TRUE), info = i)
  }
})

test_that("files with semicolons and dots are imported, unless commas are also used", {
  read <- function(...) {
    csv <- tempfile(fileext = ".csv")
    writeLines(c(...), csv)
    csvimport(csv)
  }
  # integers in another column
  data <- read("a;g;v;u", "x;l;1.5;1", "x;m;-2.25;2")
  expect_equal(data$v, c(1.5, -2.25))
  expect_equal(data$u, 1:2)
  # exponents
  expect_equal(read("a;v", "x;1.5e-3", "y;2.5")$v, c(0.0015, 2.5))
  # 1.234 could be a number with a thousands separator
  expect_s3_class(read("a;g;v;u", "x;l;1.234;1,5", "x;m;2.345;2,5")$v, "factor")
  # texts are not converted
  expect_s3_class(read("a;v", "x;1.5", "y;2.5 mg")$v, "factor")
})

test_that("the pages of the Leggimi menu are up to date", {
  read_page <- function(x) readLines(app_sys("rmd", x), encoding = "UTF-8")

  # the first version of the list is the installed one
  versions <- grep("^- +v[0-9]", read_page("news.Rmd"), value = TRUE)
  expect_match(versions[1], paste0(app_version(), "[ ,:]"))

  # versions and results of the checks are not written by hand in this page
  expect_false(any(grepl("badge|versione [0-9]+[.][0-9]", read_page("readme.Rmd"))))

  # alpha, not its complement
  alphas <- grep("alpha", read_page("test_details.Rmd"), value = TRUE)
  values <- as.numeric(sub(".*: *([0-9.]+);.*", "\\1", alphas))
  expect_true(all(values <= 0.1))
})
