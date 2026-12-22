test_that("jev_choice builds a valid choice question", {
  q <- jev_choice("Where?", c(billing = "money", bug = "broken"))
  expect_s3_class(q, "jev_question")
  expect_equal(q$type, "choice")
  expect_named(q$criteria, c("billing", "bug"))
})

test_that("jev_choice rejects unnamed criteria", {
  expect_error(jev_choice("Where?", c("a", "b")), "named")
})

test_that("jev_score builds a valid score question", {
  q <- jev_score("How urgent?", c("routine", "today", "urgent"))
  expect_equal(q$type, "score")
  expect_length(q$criteria, 3)
})

test_that("jev_score enforces 2-10 levels", {
  expect_error(jev_score("x", "only"), "between 2 and 10")
  expect_error(jev_score("x", rep("lvl", 11)), "between 2 and 10")
})

test_that("jev_noul builds a valid noul question", {
  q <- jev_noul("Escalate now?")
  expect_equal(q$type, "noul")
  expect_false("criteria" %in% names(q))
})

test_that("jev_set_key stores the key in an option", {
  jev_set_key("sk_test")
  expect_equal(jev_api_key(), "sk_test")
  options(rjev.api_key = NULL)
})

test_that("jev_api_key errors without any key", {
  options(rjev.api_key = NULL)
  old <- Sys.getenv("TYPESAFE_API_KEY")
  Sys.unsetenv("TYPESAFE_API_KEY")
  on.exit(if (nzchar(old)) Sys.setenv(TYPESAFE_API_KEY = old), add = TRUE)
  expect_error(jev_api_key(), "No Jev API key")
})

# Runs jev_decide() without network access and returns the JSON body it sends.
sent_body <- function(...) {
  sent <- NULL
  testthat::local_mocked_bindings(
    POST = function(url, ..., body) {
      sent <<- as.character(body)
      structure(
        list(
          status_code = 200L,
          headers = list(`Content-Type` = "application/json"),
          content = charToRaw('{"model":"jev-1.14.0","answers":{"q":{"type":"noul","noul":0.9}}}')
        ),
        class = "response"
      )
    },
    .package = "httr"
  )
  jev_decide(..., questions = list(q = jev_noul("Test?")), key = "test")
  sent
}

test_that("jev_decide always sends a model", {
  model_of <- function(json) jsonlite::fromJSON(json)$model
  expect_equal(model_of(sent_body("x")), "jev-latest")
  expect_equal(model_of(sent_body("x", model = NULL)), "jev-latest")
  expect_equal(model_of(sent_body("x", model = "jev-1.16.0")), "jev-1.16.0")
})

test_that("jev_decide does not round numbers in state", {
  json <- sent_body(list(lat = 45.123456789, lon = -73.987654321))
  expect_match(json, "45.123456789", fixed = TRUE)
  expect_match(json, "-73.987654321", fixed = TRUE)
})

test_that("jev_decide keeps the names of vectors, at any depth", {
  expect_match(sent_body(c(a = 1, b = 2)), '"state":{"a":1,"b":2}', fixed = TRUE)
  expect_match(sent_body(list(x = c(a = "u"))), '"state":{"x":{"a":"u"}}', fixed = TRUE)
  expect_match(sent_body(c(1, 2)), '"state":[1,2]', fixed = TRUE)
})

test_that("jev_decide sends missing and non-finite values as null", {
  json <- sent_body(list(a = NA_real_, b = NaN, c = Inf, d = NA_character_, e = NA, f = NULL))
  expect_match(
    json, '"state":{"a":null,"b":null,"c":null,"d":null,"e":null,"f":null}',
    fixed = TRUE
  )
})

test_that("jev_score keeps structured levels and drops names", {
  q <- jev_score("How bad?", list(list(what = "minor"), list(what = "major")))
  expect_equal(q$criteria, list(list(what = "minor"), list(what = "major")))
  expect_equal(jev_score("x", c(low = "a", high = "b"))$criteria, list("a", "b"))
})

# Answers successive requests with the given statuses; returns what happened.
with_statuses <- function(statuses, headers = list(), ...) {
  calls <- 0
  waits <- numeric()
  testthat::local_mocked_bindings(
    POST = function(...) {
      calls <<- calls + 1
      status <- statuses[[calls]]
      structure(
        list(
          status_code = status,
          headers = httr::insensitive(c(list(`Content-Type` = "application/json"), headers)),
          content = charToRaw(if (status == 200L) '{"model":"m"}' else '{"detail":"busy"}')
        ),
        class = "response"
      )
    },
    .package = "httr"
  )
  testthat::local_mocked_bindings(
    .jev_sleep = function(seconds) waits <<- c(waits, seconds),
    .package = "rjev"
  )
  error <- tryCatch(
    {
      jev_decide("x", list(q = jev_noul("Test?")), key = "test", ...)
      NULL
    },
    error = conditionMessage
  )
  list(calls = calls, waits = waits, error = error)
}

test_that("temporary errors are retried with an increasing wait", {
  r <- with_statuses(c(429L, 529L, 200L))
  expect_null(r$error)
  expect_equal(r$calls, 3)
  expect_true(r$waits[1] >= 0.5 && r$waits[1] <= 0.625)
  expect_true(r$waits[2] >= 1 && r$waits[2] <= 1.25)
})

test_that("retries stop after max_retries and never apply to other errors", {
  r <- with_statuses(c(529L, 529L, 529L, 200L))
  expect_equal(r$calls, 3)
  expect_match(r$error, "HTTP 529")
  expect_equal(with_statuses(c(429L, 200L), max_retries = 0)$calls, 1)
  expect_equal(with_statuses(c(422L, 200L))$calls, 1)
})

test_that("Retry-After is respected, and a long one is not waited for", {
  expect_equal(with_statuses(c(429L, 200L), list(`retry-after` = "3"))$waits, 3)
  r <- with_statuses(c(429L, 200L), list(`retry-after` = "120"))
  expect_equal(r$calls, 1)
  expect_match(r$error, "HTTP 429")
})
