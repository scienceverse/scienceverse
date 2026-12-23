test_that("defining an analysis does not run code", {
  marker <- tempfile()
  code <- sprintf("1\n}\nfile.create('%s')\nf <- function() {\n2", gsub("\\\\", "/", marker))
  expect_error(make_func("analysis_A1", code, new.env()), "has errors")
  expect_error(study() %>% add_analysis("A1", code, type = "text"))
  expect_false(file.exists(marker))

  # a study file with the same code
  s <- study() %>% add_analysis("A1", "list(x = 1)", type = "text")
  json <- jsonlite::fromJSON(study_to_json(s), simplifyVector = FALSE)
  json$analyses[[1]]$code <- as.list(strsplit(code, "\n")[[1]])
  f <- tempfile(fileext = ".json")
  jsonlite::write_json(json, f, auto_unbox = TRUE)
  expect_error(study(f))
  expect_false(file.exists(marker))
})

test_that("evaluations only contain criteria and logical operators", {
  expect_true(eval_pieces(c("(", "TRUE", "|", "FALSE", ")", "&", "!", "FALSE")))
  expect_true(is.na(eval_pieces(NA)))
  expect_error(eval_pieces(c("base::stop", "(", ")")), "only contain")

  marker <- tempfile()
  s <- study() %>%
    add_hypothesis("H1") %>%
    add_analysis("A1", "list(p = 0.01)", type = "text") %>%
    add_criterion("sig", "p", "<", 0.05) %>%
    add_eval("corroboration", "sig") %>%
    add_eval("falsification", "!sig")
  expect_equal(suppressMessages(study_analyse(s))$hypotheses[[1]]$conclusion, "corroborate")

  s$hypotheses[[1]]$corroboration$evaluation <-
    sprintf("base::file.create('%s')", gsub("\\\\", "/", marker))
  expect_warning(suppressMessages(study_analyse(s)))
  expect_false(file.exists(marker))
})

test_that("the app only starts on your own computer", {
  # do not start the app in a test
  expect_error(check_local_host("0.0.0.0"), "own computer")
  expect_true(check_local_host("127.0.0.1"))
  expect_true(check_local_host())

  code <- paste(readLines(system.file("app/app.R", package = "scienceverse")), collapse = "\n")
  expect_true(grepl("scienceverse.local_app", code, fixed = TRUE))
})
