# Jev: TypeSafe AI "System One" typed-decision API client.
#
# Official TypeSafe API:
#   POST https://api.typesafe.ai/v1/systemone
# Auth:
#   Authorization: Bearer <TYPESAFE_API_KEY>
#   Content-Type: application/json


# --- API key ---------------------------------------------------------------

#' Resolve the Jev API key
#'
#' Looks for the key in (in order): the `key` argument, the `rjev.api_key`
#' option, then the `TYPESAFE_API_KEY` environment variable.
#'
#' @param key Optional API key override.
#' @return The API key as a single string.
#' @export
jev_api_key <- function(key = NULL) {
  if (!is.null(key) && nzchar(key)) {
    return(key)
  }

  k <- getOption("rjev.api_key", NULL)
  if (!is.null(k) && nzchar(k)) {
    return(k)
  }

  k <- Sys.getenv("TYPESAFE_API_KEY")
  if (nzchar(k)) {
    return(k)
  }

  stop(
    "No Jev API key found.\n",
    "Set it with jev_set_key('<key>') or the TYPESAFE_API_KEY environment variable.\n",
    "Get a key at https://console.typesafe.ai/keys",
    call. = FALSE
  )
}

#' Set your Jev API key for the current session
#'
#' @param key A TypeSafe API key (`sk-...`).
#' @return The key, invisibly.
#' @export
jev_set_key <- function(key) {
  options(rjev.api_key = key)
  invisible(key)
}


# --- Question builders ------------------------------------------------------

#' Build a typed Jev question
#'
#' These helpers construct the typed questions passed to [jev_decide()]. Each
#' returns a `jev_question` object; the three types can be mixed freely in one
#' call.
#'
#' @param instructions A short instruction describing what to evaluate.
#' @param criteria For `jev_choice()`, a named vector/list mapping option keys
#'   to descriptions (up to 255 options). For `jev_score()`, a character vector
#'   of 2-10 ordered level descriptions (low to high), or a list when a level
#'   needs a structured description (itself a list).
#'
#' @return A `jev_question` list.
#' @name jev_question
NULL

#' @rdname jev_question
#' @export
jev_choice <- function(instructions, criteria) {
  if (is.null(names(criteria)) || any(!nzchar(names(criteria)))) {
    stop(
      "`criteria` must be a named vector/list mapping option keys to descriptions.",
      call. = FALSE
    )
  }
  criteria <- as.list(criteria)
  if (length(criteria) > 255) {
    stop("A choice question supports up to 255 options.", call. = FALSE)
  }
  structure(
    list(type = "choice", instructions = instructions, criteria = criteria),
    class = "jev_question"
  )
}

#' @rdname jev_question
#' @export
jev_score <- function(instructions, criteria) {
  # Levels are identified by position, so names are dropped. Structured (list)
  # levels are kept as they are.
  criteria <- unname(lapply(as.list(criteria), function(level) {
    if (is.list(level)) level else as.character(level)
  }))
  if (length(criteria) < 2 || length(criteria) > 10) {
    stop("A score question requires between 2 and 10 ordered levels.", call. = FALSE)
  }
  structure(
    list(type = "score", instructions = instructions, criteria = criteria),
    class = "jev_question"
  )
}

#' @rdname jev_question
#' @export
jev_noul <- function(instructions) {
  structure(
    list(type = "noul", instructions = instructions),
    class = "jev_question"
  )
}


# --- Core API --------------------------------------------------------------

#' Send state and typed questions to Jev
#'
#' Evaluates a `state` (a string, list/object, or vector/array) against a set of
#' typed questions against the official TypeSafe "System One" endpoint, all in a
#' single round trip. Answers are returned with their calibrated probabilities
#' and confidence.
#'
#' @param state The input to evaluate: a character string, a named list or
#'   named vector (JSON object), or an unnamed list or vector (JSON array).
#'   `NA`, `NaN` and infinite values are sent as JSON `null`.
#' @param questions A named list of `jev_question` objects (see
#'   [jev_choice()], [jev_score()], [jev_noul()]).
#' @param model Model to use: an alias such as `"jev-latest"` (the default), or
#'   a pinned version such as `"jev-1.16.0"`. `NULL` also means `"jev-latest"`.
#' @param key API key. Defaults to [jev_api_key()].
#' @param base_url Base URL of the API. Defaults to `"https://api.typesafe.ai"`.
#' @param timeout Timeout of each attempt, in seconds.
#' @param max_retries How many times to retry after a temporary error (HTTP 408,
#'   429, 529 or another 5xx). The wait doubles after each attempt, or follows
#'   the `Retry-After` header when the API sends one. An error asking to wait
#'   more than 30 seconds is not retried. Use `0` to disable retries.
#'
#' @return A `jev_decision` object (a list) with elements `model`, `answers`,
#'   and `usage`.
#' @export
#'
#' @examples
#' \dontrun{
#' jev_set_key("sk-...")
#' res <- jev_decide(
#'   state = "Customer: I was charged twice and nobody has replied for 3 days.",
#'   questions = list(
#'     "route" = jev_choice(
#'       "Where should this go?",
#'       c(billing = "money", bug = "broken", account = "login")
#'     ),
#'     "urgency" = jev_score(
#'       "How urgent is this?",
#'       c("routine", "today", "urgent", "critical")
#'     ),
#'     "escalate" = jev_noul("Escalate to a human now?")
#'   )
#' )
#' res
#' }
jev_decide <- function(state,
                       questions,
                       model = "jev-latest",
                       key = NULL,
                       base_url = "https://api.typesafe.ai",
                       timeout = 60,
                       max_retries = 2) {
  key <- jev_api_key(key)

  if (is.null(questions) || length(questions) == 0) {
    stop("`questions` must be a non-empty named list.", call. = FALSE)
  }
  if (is.null(names(questions)) || any(!nzchar(names(questions)))) {
    stop("`questions` must be a named list.", call. = FALSE)
  }

  questions <- lapply(questions, function(q) {
    if (inherits(q, "jev_question")) unclass(q) else q
  })

  # The API requires `model` in every request.
  body <- list(
    model = model %||% "jev-latest",
    state = state,
    questions = questions
  )

  res <- .jev_post("/v1/systemone", body, key, base_url, timeout, max_retries)
  .jev_parse_response(res, class = c("jev_decision", "jev_result", "list"))
}


# --- Internals --------------------------------------------------------------

.jev_post <- function(path, body, key, base_url, timeout, max_retries = 0) {
  key <- jev_api_key(key)
  url <- paste0(sub("/+$", "", base_url), path)

  # digits = NA keeps full precision (the default rounds to 4 decimals).
  # na = "null" because the default sends the strings "NA", "NaN" and "Inf".
  body_json <- jsonlite::toJSON(
    .jev_named_to_list(body),
    auto_unbox = TRUE, null = "null", na = "null", digits = NA
  )

  attempt <- 0
  repeat {
    res <- httr::POST(
      url,
      httr::add_headers(Authorization = paste("Bearer", key)),
      httr::content_type_json(),
      body = body_json,
      encode = "raw",
      httr::timeout(timeout)
    )
    status <- httr::status_code(res)
    temporary <- status %in% c(408, 429) || status >= 500
    if (!temporary || attempt >= max_retries) {
      return(res)
    }
    wait <- .jev_retry_wait(httr::headers(res)[["retry-after"]], attempt)
    if (wait > 30) {
      return(res)
    }
    .jev_sleep(wait)
    attempt <- attempt + 1
  }
}

# Seconds to wait before the next attempt: Retry-After when it is a number of
# seconds, otherwise 0.5, 1, 2, ... (at most 5) plus up to 25% of jitter.
.jev_retry_wait <- function(retry_after, attempt) {
  seconds <- suppressWarnings(as.numeric(retry_after %||% NA))
  if (length(seconds) == 1 && is.finite(seconds) && seconds >= 0) {
    return(seconds)
  }
  min(0.5 * 2^attempt, 5) * (1 + stats::runif(1, 0, 0.25))
}

.jev_sleep <- function(seconds) Sys.sleep(seconds)

# jsonlite drops the names of atomic vectors, so turn named vectors into lists,
# at any depth. Data frames are already handled by jsonlite.
.jev_named_to_list <- function(x) {
  if (is.data.frame(x)) {
    return(x)
  }
  if (is.atomic(x) && !is.null(names(x))) {
    return(as.list(x))
  }
  if (is.list(x)) {
    x[] <- lapply(x, .jev_named_to_list)
  }
  x
}

.jev_parse_response <- function(res, class = c("jev_result", "list")) {
  status <- httr::status_code(res)
  text <- httr::content(res, "text", encoding = "UTF-8")

  parsed <- tryCatch(
    jsonlite::fromJSON(text, simplifyVector = FALSE),
    error = function(e) NULL
  )

  if (status >= 400) {
    msg <- .jev_error_message(parsed, status)
    code <- if (!is.null(parsed$code)) parsed$code else NULL
    hint <- switch(
      as.character(status),
      "401" = " (missing, invalid, or revoked API key)",
      "402" = " (insufficient credits)",
      "403" = " (the account is inactive)",
      "404" = " (unknown endpoint)",
      "429" = " (rate limit exceeded)",
      "502" = " (upstream Jev error; retry with backoff)",
      "529" = " (Jev is temporarily overloaded; retry later)",
      ""
    )
    stop(
      "Jev API error (HTTP ", status, "): ", msg, hint,
      if (!is.null(code)) paste0(" [code: ", code, "]") else "",
      call. = FALSE
    )
  }

  structure(parsed, class = class)
}

.jev_error_message <- function(parsed, status) {
  if (is.null(parsed)) {
    return(paste0("HTTP ", status))
  }

  # Independent gateway style: {"error": "...", "code": "..."}
  if (!is.null(parsed$error)) {
    return(parsed$error)
  }

  # Official TypeSafe style: {"detail": {"message": "...", ...}} or
  # {"detail": [{"msg": "...", ...}, ...]} or {"detail": "..."}
  detail <- parsed$detail
  if (is.list(detail) && !is.null(detail$message)) {
    return(detail$message)
  }
  if (is.list(detail) && length(detail) > 0 && !is.null(detail[[1]]) &&
      is.list(detail[[1]]) && !is.null(detail[[1]]$msg)) {
    return(paste(vapply(detail, function(d) d$msg %||% "", character(1)), collapse = "; "))
  }
  if (is.character(detail)) {
    return(paste(detail, collapse = "; "))
  }

  paste0("HTTP ", status)
}

.jev_usage_line <- function(usage) {
  if (is.null(usage)) {
    return(invisible(NULL))
  }
  text <- paste0(
    "usage: ", usage$input_tokens %||% 0, " in / ",
    usage$output_tokens %||% 0, " out"
  )
  if (!is.null(usage$cost_usd)) {
    text <- paste0(text, " | $", format(usage$cost_usd, scientific = FALSE))
  }
  if (!is.null(usage$credits_remaining_usd)) {
    text <- paste0(
      text, " | credits left: $",
      format(usage$credits_remaining_usd, scientific = FALSE)
    )
  }
  cat(text, "\n")
  invisible(NULL)
}


# --- Print ------------------------------------------------------------------

#' @export
print.jev_decision <- function(x, ...) {
  cat("Jev decision", sep = "")
  if (!is.null(x$model)) cat(" | model:", x$model)
  cat("\n\n")

  answers <- x$answers %||% list()
  if (length(answers) > 0) {
    for (nm in names(answers)) {
      a <- answers[[nm]]
      type <- a$type %||% "?"
      cat(" - ", nm, " (", type, "): ", sep = "")
      if (identical(type, "choice")) {
        cat(a$choice)
        if (!is.null(a$confidence)) cat("  [conf ", a$confidence, "]", sep = "")
      } else if (identical(type, "score")) {
        cat(a$score)
        if (!is.null(a$confidence)) cat("  [conf ", a$confidence, "]", sep = "")
      } else if (identical(type, "noul")) {
        cat(a$noul)
      }
      cat("\n")
    }
  }

  .jev_usage_line(x$usage %||% NULL)

  invisible(x)
}

#' @export
print.jev_result <- function(x, ...) {
  cat("Jev result\n")
  fields <- setdiff(names(x), c("usage", "error", "code"))
  for (nm in fields) {
    val <- x[[nm]]
    val <- if (is.list(val)) paste(unlist(val), collapse = ", ") else val
    cat(" - ", nm, ": ", paste(val, collapse = ", "), "\n", sep = "")
  }
  .jev_usage_line(x$usage %||% NULL)
  invisible(x)
}

`%||%` <- function(a, b) if (is.null(a)) b else a
