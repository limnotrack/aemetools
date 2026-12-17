url <- "http://api.test"

test_that("api_request errors when no API key is available", {
  withr::local_envvar(LERNZMP_KEY = "")
  expect_error(api_request(url, "ep"), "API key is not set")
})

test_that("api_request returns the response on HTTP 200", {
  httr2::local_mocked_responses(function(req) {
    httr2::response(status_code = 200, body = charToRaw("ok"))
  })
  res <- api_request(url, "ep", api_key = "k")
  expect_equal(httr2::resp_status(res), 200)
  expect_equal(httr2::resp_body_string(res), "ok")
})

test_that("api_request sends the key header and query", {
  seen <- NULL
  httr2::local_mocked_responses(function(req) {
    seen <<- req
    httr2::response(status_code = 200)
  })
  api_request(url, "ep", query = list(a = 1), api_key = "secret")
  expect_equal(seen$headers[["Api-Key"]], "secret")
  expect_match(seen$url, "ep\\?a=1")
})

test_that("api_request reports transport failures with the underlying cause", {
  httr2::local_mocked_responses(function(req) {
    stop("Couldn't connect to server")
  })
  err <- expect_error(api_request(url, "ep", api_key = "k"),
                      "failed before a response was\\s+received")
  expect_match(conditionMessage(err), "Couldn't connect to server")
  expect_match(conditionMessage(err), "api.test/ep", fixed = TRUE)
})

test_that("api_request reports 401/403 as a rejected key", {
  for (s in c(401, 403)) {
    httr2::local_mocked_responses(function(req) {
      httr2::response(status_code = s, body = charToRaw("bad key"))
    })
    err <- expect_error(api_request(url, "ep", api_key = "k"), paste("HTTP", s))
    expect_match(conditionMessage(err), "rejected")
    expect_match(conditionMessage(err), "bad key")
  }
})

test_that("api_request reports 404 and 500 with hints and body", {
  httr2::local_mocked_responses(function(req) {
    httr2::response(status_code = 404, body = charToRaw("nope"))
  })
  err <- expect_error(api_request(url, "ep", api_key = "k"), "HTTP 404")
  expect_match(conditionMessage(err), "not found")

  httr2::local_mocked_responses(function(req) {
    httr2::response(status_code = 500, body = charToRaw("boom"))
  })
  err <- expect_error(api_request(url, "ep", api_key = "k"), "HTTP 500")
  expect_match(conditionMessage(err), "Server-side error")
  expect_match(conditionMessage(err), "boom")
})

test_that("api_request truncates long response bodies", {
  httr2::local_mocked_responses(function(req) {
    httr2::response(status_code = 500,
                    body = charToRaw(strrep("x", 5000)))
  })
  err <- expect_error(api_request(url, "ep", api_key = "k"), "HTTP 500")
  expect_lt(nchar(conditionMessage(err)), 1000)
})

test_that("api_request copes with an empty error body", {
  httr2::local_mocked_responses(function(req) {
    httr2::response(status_code = 502)
  })
  err <- expect_error(api_request(url, "ep", api_key = "k"), "HTTP 502")
  expect_no_match(conditionMessage(err), "Response body")
})
