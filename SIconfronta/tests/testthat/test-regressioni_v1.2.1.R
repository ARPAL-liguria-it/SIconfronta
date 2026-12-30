# Regression tests for the defects fixed in v1.2.1.
# For each defect at least one test failed on v1.2.0; the others check that the
# correct behaviour is unchanged.

lab <- c(10, 10.2, 9.9, 10.1, 10.05)
one_group <- data.table::data.table(an = factor(rep(c("A", "B"), each = 5)),
                                    gr = factor("lab"), v = c(lab, lab + 90))
two_groups <- data.table::data.table(an = factor("A"),
                                     gr = factor(rep(c("x", "y"), each = 5)),
                                     v = c(lab, lab + 1))

new_r <- function(aim, data) {
  reactiveValues(
    aim01 = reactiveValues(aim = aim),
    loadfile02 = reactiveValues(data = data, parvar = "an", groupvar = "gr",
                                responsevar = "v", uncertaintyvar = "u",
                                parlist = data$an)
  )
}
click_point <- function(session, key) {
  session$rootScope()$setInputs(
    `plotly_click-boxplot` = sprintf('[{"curveNumber":1,"pointNumber":%s,"key":%s}]',
                                     key - 1, key)
  )
  session$flushReact()
}
write_csv <- function(...) {
  path <- tempfile(fileext = ".csv")
  writeLines(c(...), path)
  path
}

# D1: the t-test verdict was obtained by comparing strings ----
test_that("D1: the t-test verdict agrees with the p-value for any t value", {
  base <- c(-1.2, -0.7, -0.1, 0.2, 0.6, 1.2)
  base <- (base - mean(base)) / sd(base)

  for (signif in c(0.90, 0.95, 0.99)) {
    for (alternative in c("different", "greater")) {
      tails <- ifelse(alternative == "different", 2, 1)
      for (tvalue in c(0.5, 1.5, 1.9, 2.3, 3, 5, 9.99, 10, 12.3, 19.9, 25, 39,
                       99, 101, 250)) {
        info <- paste(signif, alternative, tvalue)

        two <- fct_ttest_2samples(
          data.frame(v = c(base, base + tvalue * sqrt(2 / 6)),
                     g = factor(rep(c("a", "b"), each = 6))),
          "v", "g", significance = signif, alternative = alternative)
        expect_equal(grepl("non ", two$result),
                     tails * pt(tvalue, 10, lower.tail = FALSE) > 1 - signif,
                     info = info)

        # both above and below the reference value
        for (side in c(-1, 1)) {
          one <- fct_ttest_1sample_mu(
            data.frame(v = base + 1000 + side * tvalue / sqrt(6), g = factor("a")),
            "v", "g", "ref", 1000, significance = signif, alternative = alternative)
          expect_equal(grepl("non ", one$result),
                       tails * pt(tvalue, 5, lower.tail = FALSE) > 1 - signif,
                       info = info)
        }
      }
    }
  }
})

test_that("the one-sided test keeps the whole alpha on one side", {
  # UNI ISO 2854: the selected level is not split between the two tails
  mydata <- data.frame(v = c(lab, lab + 0.15), g = factor(rep(c("x", "y"), each = 5)))
  res <- fct_ttest_2samples(mydata, "v", "g", alternative = "greater")
  expected <- t.test(lab + 0.15, lab, alternative = "greater")
  expect_equal(res$test[["alpha"]], "0.050")
  expect_equal(res$test[["ttheo"]], sprintf("%.4f", qt(0.95, expected$parameter)))
  expect_equal(res$test[["pvalue"]], sprintf("%.4f", expected$p.value))
})

# D2: the reference of another analyte was used ----
test_that("D2: a restored analyte keeps its own reference and removed points", {
  for (aim in c("1sample_mu", "1sample_sigma", "2samples_par")) {
    mydata <- data.table::data.table(an = factor(rep(c("A", "B"), each = 6)),
                                     gr = factor("lab"),
                                     v = c(lab, 10.4, lab + 90, 100.4))
    testServer(mod_compare03_server, args = list(r = isolate(new_r(aim, mydata))), {
      set <- function(...) {
        values <- list(...)
        names(values) <- paste0(aim, "-", names(values))
        do.call(session$setInputs, values)
      }
      session$flushReact()
      session$setInputs(parameter = "A")
      set(udm = "mg", significance = "0.95", alternative = "different",
          label = "refA", mean = 10, sd = 0.1, n = 10)
      set(submit = 1)
      click_point(session, 6)
      session$setInputs(save = 1)
      saved <- r$compare03$A
      expect_equal(saved$data$rimosso, c(rep("no", 5), "s\u00EC"))

      session$setInputs(parameter = "B")
      set(label = "refB", mean = 100, sd = 0.5, n = 20)
      set(submit = 2)
      session$setInputs(save = 2)

      session$setInputs(parameter = "A")
      session$setInputs(delete = 1)
      expect_equal(savedel_flag(), "save")
      session$setInputs(save = 3)
      for (i in c("label2", "mean2", "sd2", "n2", "data", "summary", "ttest_html",
                  "ftest_html", "normality_html", "outliers_html")) {
        expect_equal(r$compare03$A[[i]], saved[[i]], info = paste(aim, i))
      }
    })
  }
})

# D3: results could be saved below the minimum number of values ----
test_that("D3: incomplete results can't be saved and are never partially updated", {
  for (aim in c("2samples", "2samples_par", "1sample_mu", "1sample_sigma")) {
    mydata <- if (aim == "2samples") two_groups else one_group
    testServer(mod_compare03_server, args = list(r = isolate(new_r(aim, mydata))), {
      set <- function(...) {
        values <- list(...)
        names(values) <- paste0(aim, "-", names(values))
        do.call(session$setInputs, values)
      }
      session$flushReact()
      session$setInputs(parameter = "A")
      set(udm = "mg", significance = "0.95", alternative = "different",
          label = "ref", mean = 10, sd = 0.1, n = 10)
      if (aim != "2samples") set(submit = 1)
      expect_equal(savedel_flag(), "save", info = aim)
      before <- reactiveValuesToList(r$compare03x)

      # one after the other, all the points of the first group are removed
      for (i in 1:5) {
        click_point(session, i)
        expect_equal(savedel_flag(), "cantsave", info = paste(aim, i))
        for (j in c("data", "summary", "ttest", "ftest")) {
          expect_equal(r$compare03x[[j]], before[[j]], info = paste(aim, i, j))
        }
      }
      session$setInputs(save = 1)
      expect_false(isTRUE(r$compare03$A$saved))

      for (i in 1:5) click_point(session, i)
      expect_equal(savedel_flag(), "save", info = aim)
      session$setInputs(save = 2)
      expect_true(r$compare03$A$saved)
    })
  }
})

# D4: values lower than 0.0001 were shown as 0 ----
test_that("D4: small numbers keep their significant figures", {
  expect_equal(format_sigfig(9.9e-5, 3L), "0.0000990")
  expect_equal(format_sigfig(5.23e-5), "0.00005230")
  expect_equal(format_sigfig(-5.23e-7, 3L), "-0.000000523")
  expect_equal(format_sigfig(9.996e-5, 3L), "0.000100")
})

test_that("D4: the format of the other numbers is unchanged", {
  expect_equal(format_sigfig(0), "0.000")
  expect_equal(format_sigfig(9.996, 3L), "10.0")
  expect_equal(format_sigfig(99.99, 3L), "100")
  expect_equal(format_sigfig(1234.5, 3L), "1234")
  expect_equal(format_sigfig(123456), "123456")
  expect_equal(format_sigfig(-0.5, 3L), "-0.500")
  expect_equal(format_sigfig(Inf), "Inf")
  expect_equal(format_sigfig(-Inf), "-Inf")
  expect_equal(format_sigfig(NA_real_), "NA")
})

# D5: with ties, a group was compared with itself ----
test_that("D5: the two groups are always distinct", {
  mydata <- data.frame(v = c(1, 2, 3, 4, 5, 0, 2, 3, 4, 6),
                       g = factor(rep(c("a", "b"), each = 5)))
  same_mean <- fct_ttest_2samples(mydata, "v", "g")
  expect_equal(same_mean$hypotheses[["h0"]], "media di a = media di b")
  expect_equal(unname(same_mean$difference[2:3]), c("-2.880", "2.880"))

  same_sd <- fct_ftest_2samples(data.frame(v = c(1:5, 11:15), g = mydata$g), "v", "g")
  expect_equal(same_sd$hypotheses[["h0"]], "varianza di a = varianza di b")

  par_mean <- fct_ttest_2samples_par("a", 10, 1, 5, "b", 10, 3, 20)
  expect_equal(par_mean$hypotheses[["h0"]], "media di a = media di b")
  half <- qt(0.975, as.numeric(par_mean$test[["dof"]])) * sqrt(1 / 5 + 9 / 20)
  expect_equal(as.numeric(par_mean$difference[["uprci"]]), half, tolerance = 1e-3)

  par_sd <- fct_ftest_2samples_par("a", 2, 5, "b", 2, 20)
  expect_equal(par_sd$hypotheses[["h0"]], "varianza di a = varianza di b")
  expect_equal(unname(par_sd$test$dof), c("4", "19"))

  en <- data.frame(response = c(10, 10), uncertainty = c(1, 3), group = c("L1", "L2"))
  res <- fct_entest_2values_unc(en, "response", "uncertainty", "group")
  expect_equal(res$hypotheses[["h0"]], "L1 = L2")
  expect_equal(res$difference[["uprci"]], "3.162")
  expect_equal(sort(ggboxplot_2values_unc(en, "group", "response", "uncertainty", "")$data$label),
               c("L1", "L2"))
})

# D6: unsaved analytes shifted the captions ----
test_that("D6: only saved analytes are used by the templates", {
  for (i in c("comparison_report.Rmd", "word_report.Rmd")) {
    code <- tempfile(fileext = ".R")
    template <- readLines(app_sys("rmd", i), encoding = "UTF-8")
    lines <- template[grep("^analytes <- ", template):grep("^ordered_analytes <- ", template)]
    envir <- list2env(list(params = list(
      loadfile02 = list(parlist = factor(c("PIOMBO", "ZINCO", "CADMIO"))),
      compare03 = list(myparameter = "CADMIO", CADMIO = list(saved = TRUE),
                       PIOMBO = list(saved = FALSE), saved_flag = 1,
                       ZINCO = list(saved = TRUE))
    )), parent = asNamespace("SIconfronta"))
    eval(parse(text = lines), envir)
    expect_equal(envir$ordered_analytes, c("ZINCO", "CADMIO"), info = i)
  }
})

# D7: the version was the latest GitHub release ----
test_that("D7: the version is the installed one and is available offline", {
  expect_equal(app_version(), paste0("v", utils::packageVersion("SIconfronta")))
  expect_equal(get_golem_config("golem_version"),
               as.character(utils::packageVersion("SIconfronta")))
  expect_match(as.character(mod_aim01_ui("x")), app_version(), fixed = TRUE)

  testServer(mod_aim01_server, args = list(r = reactiveValues()), {
    session$setInputs(aim = "2samples", yesbtn = 1)
    expect_equal(r$aim01$version, app_version())
  })
})

# D8: any column was accepted as uncertainty ----
test_that("D8: the uncertainty is a different column with valid values", {
  load_en <- function(..., expr) {
    path <- write_csv("an,gr,v,u", ...)
    r <- reactiveValues(aim01 = reactiveValues(aim = "2values_unc"))
    testServer(mod_loadfile02_server, args = list(r = r), {
      session$setInputs(file = list(name = "x.csv", datapath = path))
      session$setInputs(parvar = "an", groupvar = "gr", responsevar = "v",
                        uncertaintyvar = "u")
      expr(session, r, uncok)
    })
  }

  load_en("Cu,a,1,0.1", "Cu,b,2,0", expr = function(session, r, uncok) {
    expect_true(uncok())
    session$setInputs(uncertaintyvar = "v")
    expect_error(uncok(), "colonne diverse")
    session$setInputs(yesbtn = 1)
    expect_null(r$loadfile02$data)
    session$setInputs(uncertaintyvar = "u", yesbtn = 2)
    expect_equal(r$loadfile02$uncertaintyvar, "u")
  })
  load_en("Cu,a,1,0.1", "Cu,b,2,-1", expr = function(session, r, uncok) {
    expect_error(uncok(), "negativ")
  })
  load_en("Cu,a,1,0", "Cu,b,2,0", expr = function(session, r, uncok) {
    expect_error(uncok(), "Cu")
  })
})

test_that("D8: analytes and groups are different columns", {
  path <- write_csv("an,gr,v", paste0("Cu,a,", lab))
  r <- reactiveValues(aim01 = reactiveValues(aim = "1sample_mu"))
  testServer(mod_loadfile02_server, args = list(r = r), {
    session$setInputs(file = list(name = "x.csv", datapath = path))
    session$setInputs(parvar = "an", groupvar = "gr", responsevar = "v")
    expect_true(dataok())
    session$setInputs(groupvar = "an")
    expect_error(dataok(), "colonne diverse")
  })
})

# D9: p-values higher than 1 ----
test_that("D9: two-sided p-values agree with independent calculations", {
  base <- as.numeric(scale(c(1, 2.2, 2.9, 4.1, 5.3, 5.8)))
  for (sigma in c(0.3, 0.8, 0.999, 1, 1.001, 1.2, 3)) {
    res <- fct_chitest_1sample_sigma(data.frame(v = base, g = factor("a")),
                                     "v", "g", "ref", sigma)
    p <- pchisq(5 / sigma^2, 5)
    expect_equal(res$test$pvalue, sprintf("%.4f", 2 * min(p, 1 - p)))
    expect_equal(grepl("non ", res$result), 2 * min(p, 1 - p) > 0.05)
  }

  set.seed(1)
  x <- as.numeric(scale(rnorm(30)))
  y <- as.numeric(scale(rnorm(5)))
  for (ratio in c(1.001, 1.02, 1.5, 3, 5)) {
    res <- fct_ftest_2samples_par("a", ratio, 30, "b", 1, 5)
    expect_equal(res$test$pvalue, sprintf("%.4f", var.test(ratio * x, y)$p.value))
  }
})

# D10: the F-test verdict was based on the rounded p-value ----
test_that("D10: the F-test verdict uses the exact p-value", {
  base <- as.numeric(scale(c(1, 2.2, 2.9, 4.1, 5.3, 5.8)))
  for (p in c(0.04997, 0.05003)) {
    ratio <- sqrt(qf(1 - p / 2, 5, 5))
    res <- fct_ftest_2samples(data.frame(v = c(base, ratio * base),
                                         g = factor(rep(c("a", "b"), each = 6))),
                              "v", "g")
    expect_equal(res$test$pvalue, "0.0500")
    expect_equal(grepl("non ", res$result), p > 0.05)
  }
})

# D11: identical or missing values closed the session ----
test_that("D11: identical values are reported and can't be saved", {
  for (aim in c("2samples", "2samples_par", "1sample_mu", "1sample_sigma")) {
    mydata <- data.table::copy(if (aim == "2samples") two_groups else one_group)
    mydata$v[1:5] <- 10
    expect_no_warning(
      testServer(mod_compare03_server, args = list(r = isolate(new_r(aim, mydata))), {
        session$flushReact()
        session$setInputs(parameter = "A")
        inputs <- list("0.95", "different", "mg", "ref", 10, 0.1, 10, 1)
        names(inputs) <- paste0(aim, "-", c("significance", "alternative", "udm",
                                            "label", "mean", "sd", "n", "submit"))
        do.call(session$setInputs, inputs)
        expect_equal(savedel_flag(), "cantsave", info = aim)
      })
    )
  }
  expect_match(test_problem(data.frame(response = rep(5, 5), group = "a", outlier = FALSE)),
               "tutti uguali")
})

load_message <- function(path, aim = "1sample_mu") {
  message <- NULL
  testServer(mod_loadfile02_server,
             args = list(r = reactiveValues(aim01 = reactiveValues(aim = aim))), {
    session$setInputs(file = list(name = "x.csv", datapath = path))
    session$setInputs(parvar = "Parametro", groupvar = "Gruppo",
                      responsevar = "Concentrazione")
    # the message is shown in place of the table
    message <<- tryCatch({output$datatable; ""}, error = conditionMessage)
    session$setInputs(yesbtn = 1)
    if (nzchar(message)) expect_null(r$loadfile02$data)
  })
  message
}

test_that("D11: files with empty cells are refused with a clear message", {
  header <- "Parametro,Gruppo,Concentrazione"
  rows <- paste0("Cu,strumento 1,", c(15.1, 15.2, 15.6, 15.7, 15.8, 16))
  expect_equal(load_message(write_csv(header, rows)), "")
  expect_equal(load_message(write_csv(header, rows, "")), "")

  expect_match(load_message(write_csv(header, rows[1], "Cu,strumento 1,", rows[-1])),
               "1 cella vuota: riga 3, colonna Concentrazione", fixed = TRUE)
  expect_match(load_message(write_csv(header, rows, " ,strumento 1,3", "Cu,,4")),
               "2 celle vuote: riga 8, colonna Parametro; riga 9, colonna Gruppo",
               fixed = TRUE)
})

# D14: the rows after an empty or incomplete one were silently discarded ----
test_that("D14: files that are not completely read are refused", {
  header <- "Parametro,Gruppo,Concentrazione"
  rows <- paste0("Cu,strumento 1,", 1:6)
  for (wrong in c("", "Cu,strumento 1", "Cu,strumento 1,5,6")) {
    expect_match(load_message(write_csv(header, rows, wrong, rows)),
                 "non \u00E8 stato letto per intero.*riga 8", info = wrong)
  }
})

# D13: a removed point was not restored by a second click ----
test_that("D13: clicking twice on the same point restores it", {
  for (aim in c("2samples", "2samples_par", "1sample_mu", "1sample_sigma")) {
    mydata <- if (aim == "2samples") two_groups else one_group
    module <- switch(aim, "2samples" = mod_compare031_2samples_server,
                     "2samples_par" = mod_compare032_2samples_par_server,
                     "1sample_mu" = mod_compare033_1sample_mu_server,
                     "1sample_sigma" = mod_compare034_1sample_sigma_server)
    r <- isolate(new_r(aim, mydata))
    isolate(r$compare03 <- reactiveValues(myparameter = "A", A = list(saved = FALSE)))
    expect_no_warning(testServer(module, args = list(r = r), {
      session$setInputs(udm = "mg", significance = "0.95", alternative = "different",
                        label = "ref", mean = 10, sd = 0.1, n = 10)
      session$setInputs(submit = 1)
      # the client sends the event also when its value does not change
      for (i in 1:3) {
        session$rootScope()$setInputs(`plotly_click-boxplot` = NULL)
        click_point(session, 2)
        expect_equal(which(is_outlier()), if (i %% 2 == 1) 2 else integer(0),
                     info = paste(aim, i))
      }
    }))
  }
})

# Other differences between the screen and the report ----
test_that("removed points do not affect the reference lines on the screen", {
  mydata <- data.frame(key = 1:6, outlier = c(rep(FALSE, 5), TRUE),
                       response = c(lab, 20), group = factor("lab"))
  plot <- plotly::plotly_build(boxplot_1sample_sigma(mydata, "gr", "v", "ref", 0.1, ""))
  expect_equal(sort(vapply(plot$x$layout$shapes, `[[`, numeric(1), "y0")),
               mean(lab) + c(-0.2, 0.2))
})

# D15: the points of the report plots were also moved along the vertical axis ----
test_that("D15: the points of the report plots are drawn at their value", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  values <- c(29.9, 11.4, 25.3, 16.5, 21.1, 40.2)
  one <- data.table::data.table(g = factor("a"), v = values, rimosso = "no")
  two <- rbind(one, data.table::data.table(g = factor("b"), v = values + 1, rimosso = "no"))
  par2 <- data.frame(index = c("mean", "sd", "n"), a = c(24, 10, 6), b = c(24, 10, 6))
  plots <- list(ggboxplot_2samples(two, "g", "v", ""),
                ggboxplot_2samples_par(one, "g", "v", "", "b", par2),
                ggboxplot_1sample_mu(one, "g", "v", "rif", 24, ""),
                ggboxplot_1sample_sigma(one, "g", "v", "rif", 10, ""))
  for (i in seq_along(plots)) {
    # the second layer has the points
    drawn <- ggplot2::layer_data(plots[[i]], 2)$y
    expect_equal(sort(drawn), sort(if (i == 1) two$v else one$v), info = i)
  }
})
