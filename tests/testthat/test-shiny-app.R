context("Test the Shiny app")

app_file <- system.file("shiny-examples", "shiny.R", package = "JustifyAlpha")

load_app <- function() {
  for (p in c("shinydashboard", "pwr")) skip_if_not_installed(p)
  env <- new.env(parent = globalenv())
  suppressPackageStartupMessages(app <- source(app_file, local = env)$value)
  list(app = app, env = env)
}

start_values <- function(session, ...) {
  values <- list(error = "balance", costT1T2 = 4, priorH1H0 = 1,
                 test = "two.sample", effect = 0.5, n = 64, alternative = "two.sided", groups = 2,
                 error2 = "balance", costT1T22 = 4, priorH1H02 = 1, errorrate2 = 0.05,
                 test2 = "two.sample", effect2 = 0.5, alternative2 = "two.sided", groups2 = 2,
                 evidence = 3, evidence2 = 3)
  do.call(session$setInputs, utils::modifyList(values, list(...)))
}

test_that("the app does not evaluate text from a visitor", {
  code <- paste(readLines(app_file, warn = FALSE), collapse = "\n")
  expect_false(grepl("textAreaInput|textInput|eval\\(|parse\\(", code))
})

test_that("the power functions are the ones they should be", {
  build <- load_app()$env$build_power_function
  power <- function(text, x = 0.05) eval(parse(text = text))
  expect_equal(power(build("two.sample", 0.5, 64)), pwr::pwr.t.test(d = 0.5, n = 64)$power)
  expect_equal(power(build("paired", 0.3, 50, "greater")),
               pwr::pwr.t.test(d = 0.3, n = 50, type = "paired", alternative = "greater")$power)
  expect_equal(power(build("one.sample", 0.3, 50)), pwr::pwr.t.test(d = 0.3, n = 50, type = "one.sample")$power)
  expect_equal(power(build("anova", 0.171875, 100, k = 3)), pwr::pwr.anova.test(f = 0.171875, n = 100, k = 3)$power)
  # two one-sided z-tests, power when the true effect is 0
  se <- sqrt(2 / 200)
  expect_equal(power(build("equivalence", 0.4, 200)),
               pnorm(0.4 / se - qnorm(0.95)) - pnorm(-0.4 / se + qnorm(0.95)))
  expect_equal(power(build("equivalence", 0.1, 10)), 0)
  expect_true(grepl("n = sample_n", build("two.sample", 0.5)))
})

test_that("the app gives the same alpha level as optimal_alpha()", {
  a <- load_app()
  expected <- optimal_alpha("pwr::pwr.t.test(d = 0.5, n = 64, sig.level = x, type = 'two.sample', alternative = 'two.sided')$power",
                            costT1T2 = 4, priorH1H0 = 1, error = "balance")
  suppressWarnings(shiny::testServer(a$app, {
    start_values(session)
    session$setInputs(power_start = 1)
    expect_true(grepl(round(expected$alpha, 4), output$alpha1Box$html, fixed = TRUE))
    expect_true(grepl(round(expected$beta, 4), output$beta1Box$html, fixed = TRUE))
  }))
})

test_that("code sent as the value of an input is not run", {
  a <- load_app()
  marker <- tempfile()
  payload <- sprintf("{ file.create('%s'); 1 - 1337*7 }  # sig.level = x", gsub("\\\\", "/", marker))
  bad <- list(payload, c("two.sample", payload), NULL, NA, list(payload), Inf)
  suppressWarnings(shiny::testServer(a$app, {
    click <- 0
    for (tab in c("", "2")) {
      for (field in c("test", "effect", "n", "alternative", "groups", "error", "costT1T2", "priorH1H0", "errorrate")) {
        for (value in bad) {
          if (tab == "" && field == "errorrate") next
          if (tab == "2" && field == "n") next
          start_values(session)
          changed <- stats::setNames(list(value), paste0(field, tab))
          # the number of groups is only used for an ANOVA
          if (field == "groups") changed[[paste0("test", tab)]] <- "anova"
          do.call(session$setInputs, changed)
          click <- click + 1
          do.call(session$setInputs, stats::setNames(list(click), paste0("power_start", tab)))
          expect_false(file.exists(marker))
          # no result was calculated
          expect_error(if (tab == "") output$alpha1Box else output$alpha1Box2)
        }
      }
    }
    # the text box of earlier versions is ignored
    start_values(session, test = "nonsense", power_function = payload, power_function2 = payload)
    session$setInputs(power_start = click + 1)
    expect_false(file.exists(marker))
  }))
})
