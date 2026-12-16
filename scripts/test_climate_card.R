#!/usr/bin/env Rscript

# A statistic stays on one line of the page (2026-12-06).
#
# Climate layer 2026-12-4's climate_nbsp() puts a no-break space on each side of
# the "=" in "r = " and "p = " and between a number and "°C", so a phone does
# not break a statistic from its value. It goes where a line becomes HTML: the
# driver card's setting, driver and caveat lines, the "in context" line and the
# modal's setting line, and the association scan's "shuffle-null p". Not the
# "Why this driver" line (table text, which holds no statistic) and nothing
# written to a file. Static checks over server.R and ui.R; the server.R pair fail
# on main 3bfea15, where those lines go onto the page as plain text, and the
# ui.R one on main 2dcc9e3. Run from the repository root:
#   Rscript --vanilla scripts/test_climate_card.R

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

nbsp_call <- function(e) is.call(e) && identical(e[[1]], as.name("climate_nbsp"))
class_of <- function(e) {
  k <- if (is.null(names(e))) integer() else which(names(e) == "class")
  if (length(k) == 1L && is.character(e[[k]])) e[[k]] else NA_character_
}
uses <- list()
blocks <- list()
walk <- function(e, parent = NULL) {
  if (!is.call(e)) return(invisible())
  guard <- is.call(parent) && identical(parent[[1]], as.name("is.null"))
  key <- if (identical(e[[1]], as.name("$")) && identical(e[[2]], as.name("ln")) &&
             as.character(e[[3]]) %in% c("setting", "driver", "caveat")) as.character(e[[3]])
         else if (identical(e[[1]], as.name("sprintf")) && is.character(e[[2]]) &&
                  grepl("shuffle-null <b>p = ", e[[2]], fixed = TRUE)) "shuffle_p"
         else NULL
  if (!is.null(key) && !guard) uses[[length(uses) + 1L]] <<- data.frame(key = key, wrapped = nbsp_call(parent))
  cls <- class_of(e)
  if (!is.na(cls) && (startsWith(cls, "ec-clim-line") || identical(cls, "clim-context"))) {
    nm <- names(e)
    if (is.null(nm)) nm <- rep("", length(e))
    body <- as.list(e)[-1L][!nzchar(nm[-1L])]
    blocks[[length(blocks) + 1L]] <<-
      data.frame(class = cls, wrapped = length(body) > 0L && all(vapply(body, nbsp_call, logical(1))))
  }
  for (i in seq_along(e)[-1L]) if (!identical(e[[i]], quote(expr = ))) walk(e[[i]], e)
}
for (ex in parse("server.R", keep.source = FALSE)) walk(ex)
uses <- do.call(rbind, uses)
blocks <- do.call(rbind, blocks)

want <- c(setting = 2L, driver = 1L, caveat = 1L, shuffle_p = 1L)
got <- if (is.null(uses)) integer(length(want)) else as.integer(table(factor(uses$key, names(want))))
check(!is.null(uses) && all(uses$wrapped) && identical(got, unname(want)),
      sprintf("server.R: the card's setting, driver and caveat lines, the modal's setting line and the shuffle-null p pass through climate_nbsp() (found %s)",
              paste(sprintf("%s %d", names(want), got), collapse = ", ")))
check(!is.null(blocks) && all(blocks$wrapped) && sum(startsWith(blocks$class, "ec-clim-line")) == 3L &&
        sum(blocks$class == "clim-context") == 1L,
      "server.R: each ec-clim-line div and the \"in context\" paragraph carry their text through climate_nbsp()")

# 2026-12-15: a statistic typed into ui.R goes through climate_nbsp() as well.
# The Population tab's "Driver comparison" popover says "r = -0.50", which split
# at 320 px. Fails on main 2dcc9e3, where that sentence is a plain string.
sign_re <- paste0("(?<![[:alnum:]_.])[rp] (=|<|>|", intToUtf8(8804L), "|", intToUtf8(8805L),
                  "|&lt;|&gt;|&le;|&ge;) [-+", intToUtf8(8722L), "]?[0-9]")
ui_stats <- list()
walk_ui <- function(e, parent = NULL) {
  if (is.character(e) && length(e) == 1L && !is.na(e) && grepl(sign_re, e, perl = TRUE))
    ui_stats[[length(ui_stats) + 1L]] <<- data.frame(text = substr(e, 1L, 50L), wrapped = nbsp_call(parent))
  if (is.call(e)) for (i in seq_along(e)[-1L]) if (!identical(e[[i]], quote(expr = ))) walk_ui(e[[i]], e)
}
for (ex in parse("ui.R", keep.source = FALSE, encoding = "UTF-8")) walk_ui(ex)
ui_stats <- do.call(rbind, ui_stats)
check(!is.null(ui_stats) && all(ui_stats$wrapped),
      sprintf("ui.R: each r or p statistic typed into the page passes through climate_nbsp() (%s)",
              if (is.null(ui_stats)) "none found" else
                paste(sprintf("%s\"%s...\"", ifelse(ui_stats$wrapped, "", "NOT WRAPPED "), trimws(ui_stats$text)), collapse = "; ")))

cat(sprintf("\nAll %d climate card checks passed.\n", passed))
