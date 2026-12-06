#!/usr/bin/env Rscript

# An observer that sets a value the outputs read runs before those outputs
# (2026-12-06).
#
# Shiny 1.14's browser refuses a whole flush ("Shiny server has sent a value for
# the output 'X', but the output is in an unexpected state of: 'invalidated'")
# when an observer at priority 0 sets a reactive value that an output reads
# beside the observer's own trigger, and the output was reported hidden in the
# same client message: the output ran first, the setter invalidated it again,
# and its first value still went out. On a phone that left Water Chemistry on
# the site just left. Here the leaderboard observer sets rv$lb_view, which the
# leaderboard, its banner and the podium read beside input$leaderCat, so it runs
# at a priority above 0. A static check over server.R; it fails on main 2f0087c.
# Run from the repository root:
#   Rscript --vanilla scripts/test_setter_priority.R

args <- commandArgs(trailingOnly = FALSE)
file_arg <- sub("^--file=", "", args[grepl("^--file=", args)])
root <- if (length(file_arg)) normalizePath(file.path(dirname(file_arg), "..")) else
  normalizePath(".")
setwd(root)

passed <- 0L
check <- function(ok, label) {
  if (!isTRUE(ok)) stop(sprintf("FAIL: %s", label), call. = FALSE)
  passed <<- passed + 1L
  cat(sprintf("PASS %02d: %s\n", passed, label))
}

dep <- function(e) paste(deparse(e, width.cutoff = 500L), collapse = " ")
head_name <- function(e) if (is.call(e) && is.name(e[[1]])) as.character(e[[1]]) else ""
find_calls <- function(e, pred) {
  out <- list()
  walk <- function(x) {
    if (!is.call(x)) return(invisible())
    if (pred(x)) out[[length(out) + 1L]] <<- x
    for (i in seq_along(x)[-1L]) if (!identical(x[[i]], quote(expr = ))) walk(x[[i]])
  }
  walk(e)
  out
}

srv <- parse("server.R", keep.source = FALSE)
observers <- unlist(lapply(srv, find_calls, function(x) head_name(x) %in% c("observe", "observeEvent")),
                    recursive = FALSE)
handler <- function(o) {
  m <- if (head_name(o) == "observe") match.call(shiny::observe, o) else match.call(shiny::observeEvent, o)
  list(body = if (head_name(o) == "observe") m$x else m$handlerExpr, priority = m$priority)
}
sets_view <- function(body) length(find_calls(body, function(x)
  head_name(x) == "<-" && length(x) == 3L && identical(dep(x[[2]]), "rv$lb_view") &&
    head_name(x[[3]]) == "leaderboard_by")) > 0L
setters <- Filter(function(o) sets_view(handler(o)$body), observers)
check(length(setters) == 1L,
      sprintf("server.R has one observer that sets rv$lb_view from leaderboard_by() (found %d)", length(setters)))

# The outputs that read rv$lb_view also read input$leaderCat, the observer's trigger.
outputs <- unlist(lapply(srv, find_calls, function(x)
  head_name(x) == "<-" && length(x) == 3L && grepl("^output\\$", dep(x[[2]]))), recursive = FALSE)
readers <- Filter(function(o) grepl("rv$lb_view", dep(o[[3]]), fixed = TRUE), outputs)
reader_names <- sort(vapply(readers, function(o) sub("^output\\$", "", dep(o[[2]])), character(1)))
check(all(c("famePodium", "leaderBanner", "leaderboard") %in% reader_names) &&
        all(vapply(readers, function(o) grepl("input$leaderCat", dep(o[[3]]), fixed = TRUE), logical(1))),
      sprintf("the outputs reading rv$lb_view (%s) also read input$leaderCat", paste(reader_names, collapse = ", ")))

prio <- handler(setters[[1]])$priority
prio_value <- if (is.numeric(prio)) prio else NA_real_
check(length(prio_value) == 1L && isTRUE(prio_value > 0),
      sprintf("the rv$lb_view observer runs before the outputs (priority %s, needs above 0)",
              if (is.null(prio)) "0 by default" else dep(prio)))

cat(sprintf("\nAll %d setter-priority checks passed.\n", passed))
