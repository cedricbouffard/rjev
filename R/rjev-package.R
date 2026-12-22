#' Jev: typed, calibrated decisions from text
#'
#' Jev is TypeSafe AI's "System One" model. Instead of generating free text, it
#' evaluates typed questions against a `state` and returns structured answers
#' with calibrated probabilities that your code can branch on directly. This
#' package clients the official TypeSafe API at \url{https://api.typesafe.ai}.
#'
#' Three question types are supported, and can be mixed in a single call:
#' \itemize{
#'   \item `choice` — pick one labelled option (returns `choice`,
#'     `probabilities`, `confidence`).
#'   \item `score` — place the input on an ordered 2-10 level scale (returns a
#'     fractional `score`, per-level `probabilities`, and `confidence`).
#'   \item `noul` — a calibrated yes/no probability from 0 to 1.
#' }
#'
#' @name rjev-package
#' @keywords internal
"_PACKAGE"
