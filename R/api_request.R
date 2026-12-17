#' Request data from the LERNZMP API
#' 
#' Handles authentication, error checking, and returns the raw response.
#'
#' @param api_url character; base URL of the API.
#' @param endpoint character; specific API endpoint to call.
#' @param query list; named list of query parameters.
#' @param api_key character; API key for authentication. If NULL, will look for
#' the key in the LERNZMP_KEY environment variable. If that is not set, will 
#' throw an error.
#' @param headers list; additional headers to include in the request. Defaults 
#' to an empty list.
#'
#' @returns The raw response object from httr2; parsing is left to the caller.
#' @export
#' @importFrom httr2 request req_url_path_append req_url_query req_headers
#' @importFrom httr2 req_perform resp_status resp_body_string req_error
#' @importFrom httr2 resp_status_desc
#' @importFrom rlang `!!!`
#' @importFrom cli cli_abort
 
api_request <- function(api_url, endpoint, query = list(), api_key = NULL, 
                        headers = list()) {
  if (is.null(api_key)) {
    api_key <- Sys.getenv("LERNZMP_KEY")
    if (api_key == "") {
      cli::cli_abort("API key is not set. Please provide it or set the 
                     'LERNZMP_KEY' environment variable.")
    }
  }
  
  req <- httr2::request(api_url) |>
    httr2::req_url_path_append(endpoint) |>
    httr2::req_url_query(!!!query) |>
    httr2::req_headers(`Api-Key` = api_key, !!!headers) |>
    # Return HTTP 4xx/5xx responses rather than erroring so we can report the
    # status and body ourselves.
    httr2::req_error(is_error = function(resp) FALSE)

  full_url <- paste(api_url, endpoint, sep = "/")

  # Only transport-level failures (DNS, refused connection, timeout, TLS...)
  # reach this handler; keep the underlying error as the parent.
  res <- tryCatch(
    httr2::req_perform(req),
    error = function(e) {
      cli::cli_abort(
        c("API request to {.url {full_url}} failed before a response was received.",
          "i" = "Is the server running and reachable?"),
        parent = e, call = NULL
      )
    }
  )

  status <- httr2::resp_status(res)
  if (status == 200) {
    return(res) # leave parsing up to the caller
  }

  body <- tryCatch(httr2::resp_body_string(res), error = function(e) "")
  body <- trimws(substr(body, 1, 500)) # avoid dumping huge HTML error pages
  hint <- if (status %in% c(401, 403)) {
    "API key was rejected; check the 'LERNZMP_KEY' environment variable."
  } else if (status == 404) {
    "Endpoint or resource not found."
  } else if (status >= 500) {
    "Server-side error; the API may be down or misconfigured."
  }

  msgs <- c(
    "API request to {.url {full_url}} failed with HTTP {status} {httr2::resp_status_desc(res)}."
  )
  if (!is.null(hint)) msgs <- c(msgs, "i" = hint)
  if (nzchar(body)) msgs <- c(msgs, "x" = "Response body: {body}")
  cli::cli_abort(msgs, call = NULL)
}
