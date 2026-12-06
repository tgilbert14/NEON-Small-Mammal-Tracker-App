#!/usr/bin/env Rscript

# A tab chosen the moment a site is ready must stay chosen (2026-12-05).
#
# A load ends with nav_select("tabs", land), which reaches the browser with the
# rest of that flush, while a custom message goes out at once. Sent beside the
# nav_select(), "ready" (loadDone, which lifts the loading overlay) reached the
# browser first, and a tab chosen in that moment was switched back when the
# flush arrived: 9 of 9 cold loads and 3 of 3 site changes on main 8ae6355. So
# the server sends countUp and loadDone from session$onFlushed(), and the hero
# count-up no longer lifts the overlay itself (it renders partway through that
# same flush). These are static checks over server.R, www/app.js and
# www/styles.css; the browser check is scripts/check_tab_after_load.mjs. Every check after the
# first fails on 8ae6355. Run from the repository root:
#   Rscript --vanilla scripts/test_ready_signal.R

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

on_session <- function(f, fn) is.call(f) && identical(f[[1]], as.name("$")) &&
  identical(f[[2]], as.name("session")) && identical(f[[3]], as.name(fn))
is_fun <- function(e) is.call(e) && identical(e[[1]], as.name("function"))
is_missing_arg <- function(e) identical(e, quote(expr = ))

# ---- walk server.R in source order -------------------------------------------
# Every function body is its own scope, except a function handed to
# session$onFlushed(): its calls belong to the scope that registered it and are
# marked as sent after the flush. Recorded: each nav_select() and each countUp or
# loadDone send, with its scope, the named function it sits in, whether it is
# inside session$onFlushed(), and whether it sits in an if-branch that returns
# (a load that ends early: refused, empty or failed).
events <- list()
scope_n <- 0L
record <- function(kind, scope, fn, flushed, early)
  events[[length(events) + 1L]] <<- data.frame(i = length(events) + 1L, kind = kind, scope = scope,
                                               fn = fn, flushed = flushed, early = early,
                                               stringsAsFactors = FALSE)
returns <- function(b) {
  if (!is.call(b)) return(FALSE)
  if (identical(b[[1]], as.name("return"))) return(TRUE)
  identical(b[[1]], as.name("{")) &&
    any(vapply(as.list(b)[-1L], function(x) is.call(x) && identical(x[[1]], as.name("return")), logical(1)))
}
walk <- function(e, scope, fn, flushed, early = FALSE) {
  if (!is.call(e)) return(invisible())
  head <- e[[1]]
  if (identical(head, as.name("<-")) && length(e) == 3L && is.name(e[[2]]) && is_fun(e[[3]])) {
    scope_n <<- scope_n + 1L
    walk(e[[3]][[3]], scope_n, as.character(e[[2]]), FALSE)
    return(invisible())
  }
  if (is_fun(e)) {
    scope_n <<- scope_n + 1L
    walk(e[[3]], scope_n, fn, FALSE)
    return(invisible())
  }
  if (identical(head, as.name("nav_select"))) record("nav_select", scope, fn, flushed, early)
  if (on_session(head, "sendCustomMessage") && length(e) >= 2L && is.character(e[[2]]) &&
      e[[2]] %in% c("countUp", "loadDone"))
    record(e[[2]], scope, fn, flushed, early)
  if (on_session(head, "onFlushed")) {
    for (i in seq_along(e)[-1L]) {
      if (is_missing_arg(e[[i]])) next
      if (is_fun(e[[i]])) walk(e[[i]][[3]], scope, fn, TRUE, early) else walk(e[[i]], scope, fn, flushed, early)
    }
    return(invisible())
  }
  if (identical(head, as.name("if"))) {
    walk(e[[2]], scope, fn, flushed, early)
    for (i in seq_along(e)[-(1:2)]) walk(e[[i]], scope, fn, flushed, early || returns(e[[i]]))
    return(invisible())
  }
  for (i in seq_along(e)[-1L]) if (!is_missing_arg(e[[i]])) walk(e[[i]], scope, fn, flushed, early)
}
for (ex in parse("server.R", keep.source = FALSE)) walk(ex, 0L, "<top>", FALSE)
ev <- do.call(rbind, events)
check(!is.null(ev) && any(ev$kind == "nav_select") && any(ev$kind == "loadDone"),
      "server.R parses and has nav_select() calls and loadDone sends to check")

# 1. The hero count-up starts after the flush that renders the hero.
cu <- ev[ev$kind == "countUp", , drop = FALSE]
check(nrow(cu) >= 1L && all(cu$flushed),
      "every countUp is sent from session$onFlushed()")

# 2. In any scope, a ready message sent after that scope's nav_select() waits for
#    the flush (a refused load's early loadDone comes before any tab switch).
late <- do.call(rbind, lapply(split(ev, ev$scope), function(s) {
  nav <- s$i[s$kind == "nav_select"]
  if (!length(nav)) return(NULL)
  s[s$kind %in% c("countUp", "loadDone") & s$i > min(nav) & !s$flushed, , drop = FALSE]
}))
check(is.null(late) || nrow(late) == 0L,
      sprintf("no countUp or loadDone goes out at once after a nav_select() in the same function%s",
              if (is.null(late) || !nrow(late)) "" else
                paste0(" (sent at once in: ", paste(unique(late$fn), collapse = ", "), ")")))

# 3. ingest() still says ready on a successful load, after its flush.
ing <- ev[ev$fn == "ingest", , drop = FALSE]
check(any(ing$kind == "nav_select") && any(ing$kind == "loadDone" & ing$flushed) &&
        any(ing$kind == "countUp" & ing$flushed),
      "ingest() selects the landing tab, then sends countUp and loadDone from session$onFlushed()")
# ... and the load path says ready at once only where a load ends early.
now <- ev[ev$fn %in% c("ingest", "load_site") & ev$kind == "loadDone" & !ev$flushed, , drop = FALSE]
check(nrow(now) >= 1L && all(now$early),
      "ingest() and load_site() send loadDone at once only in a branch that returns (refused, empty or failed)")

# 4. load_site()'s branch for a site that is already open: nothing loads, but the
#    search tab's "Go to this site" queued nav_select("tabs", "overview") before
#    calling it, so its loadDone also waits for the flush.
find_if <- function(e, pred) {
  if (!is.call(e)) return(NULL)
  if (identical(e[[1]], as.name("if")) && pred(e[[2]])) return(e)
  for (i in seq_along(e)[-1L]) {
    if (is_missing_arg(e[[i]])) next
    hit <- find_if(e[[i]], pred)
    if (!is.null(hit)) return(hit)
  }
  NULL
}
srv <- parse("server.R", keep.source = FALSE)
load_site_def <- NULL
find_def <- function(e, name) {
  if (!is.call(e)) return(NULL)
  if (identical(e[[1]], as.name("<-")) && length(e) == 3L && identical(e[[2]], as.name(name)) && is_fun(e[[3]]))
    return(e[[3]])
  for (i in seq_along(e)[-1L]) {
    if (is_missing_arg(e[[i]])) next
    hit <- find_def(e[[i]], name)
    if (!is.null(hit)) return(hit)
  }
  NULL
}
for (ex in srv) if (is.null(load_site_def)) load_site_def <- find_def(ex, "load_site")
open_branch <- if (!is.null(load_site_def))
  find_if(load_site_def[[3]], function(cond) any(grepl("loaded_key", deparse(cond), fixed = TRUE)))
events <- list(); scope_n <- 0L
if (!is.null(open_branch)) walk(open_branch[[3]], 0L, "load_site", FALSE)
ob <- do.call(rbind, events)
check(!is.null(ob) && any(ob$kind == "loadDone") && all(ob$flushed[ob$kind == "loadDone"]),
      "load_site(): a site that is already open lifts the overlay from session$onFlushed()")

# ---- www/app.js ----------------------------------------------------------------
# Only the server's loadDone lifts the overlay. The 95-second safety net
# (smtSafetyTimer = setTimeout(smtLoadDone, 5000) inside smtLoadStart) passes the
# function, it does not call it, and is not counted.
js <- readLines("www/app.js", warn = FALSE)
code <- js[!grepl("^\\s*(//|/\\*|\\*)", js)]
calls <- grep("smtLoadDone\\s*\\(", code, value = TRUE)
calls <- calls[!grepl("function\\s+smtLoadDone\\s*\\(", calls)]
js_nc <- paste(code, collapse = "\n")
done_block <- regmatches(js_nc, regexpr(
  'Shiny\\.addCustomMessageHandler\\("loadDone", function \\(_?msg\\) \\{[\\s\\S]*?\\}\\);', js_nc, perl = TRUE))
check(length(calls) == 1L && length(done_block) == 1L &&
        lengths(regmatches(done_block, gregexpr("smtLoadDone\\s*\\(", done_block, perl = TRUE))) == 1L,
      sprintf("www/app.js: only the loadDone handler calls smtLoadDone() (found %d call%s)",
              length(calls), if (length(calls) == 1L) "" else "s"))
start <- grep("^function animateCount\\(", js)
end <- if (length(start) == 1L) start - 1L + which(grepl("^\\}", js[start:length(js)]))[1] else NA
check(length(start) == 1L && !is.na(end) && !any(grepl("smtLoadDone", js[start:end], fixed = TRUE)),
      "www/app.js: the hero count-up (animateCount) does not lift the overlay")

# 5. The safety net (2026-12-06). When no loadDone comes, smtLoadStart() shows a
#    note at 90 s and lifts the overlay 5 s later. Each step's timer is stored in
#    smtSafetyTimer, which smtLoadDone() and the next smtLoadStart() clear first.
#    The 5 s lift used to be an unstored setTimeout inside the 90 s callback, so a
#    late loadDone and a new start inside those 5 s let the earlier load's lift
#    close the new load's overlay. These three checks fail on main 2f0087c.
src <- paste(js, collapse = "\n")
src <- gsub("/\\*.*?\\*/", "", src, perl = TRUE)                   # block comments out
src <- gsub("(^|[^:\"'\\\\])//[^\n]*", "\\1", src, perl = TRUE)    # line comments out
body_of <- function(src, name) {
  at <- regexpr(sprintf("function %s(", name), src, fixed = TRUE)
  if (at < 0) return("")
  chars <- strsplit(substring(src, at), "")[[1]]
  open <- match("{", chars)
  if (is.na(open)) return("")
  depth <- 0L
  for (i in seq.int(open, length(chars))) {
    if (chars[i] == "{") depth <- depth + 1L
    if (chars[i] == "}") {
      depth <- depth - 1L
      if (depth == 0L) return(paste(chars[(open + 1L):(i - 1L)], collapse = ""))
    }
  }
  ""
}
count_of <- function(x, re) sum(gregexpr(re, x, perl = TRUE)[[1]] > 0)
load_start <- body_of(src, "smtLoadStart")
load_done <- body_of(src, "smtLoadDone")
n_set <- count_of(load_start, "\\bsetTimeout\\s*\\(")
n_kept <- count_of(load_start, "\\bsmtSafetyTimer\\s*=\\s*setTimeout\\s*\\(")
check(n_set >= 2L && n_kept == n_set,
      sprintf("www/app.js: every timer smtLoadStart() sets is stored in smtSafetyTimer (%d of %d)", n_kept, n_set))
lift_re <- "\\bsmtSafetyTimer\\s*=\\s*setTimeout\\s*\\(\\s*smtLoadDone\\s*,\\s*5000\\s*\\)"
check(count_of(src, "\\bsetTimeout\\s*\\(\\s*smtLoadDone\\b") == 1L && count_of(load_start, lift_re) == 1L,
      "www/app.js: the one timed lift is smtSafetyTimer = setTimeout(smtLoadDone, 5000), inside smtLoadStart()")
clear_at <- regexpr("clearTimeout(smtSafetyTimer)", load_start, fixed = TRUE)
set_at <- regexpr("smtSafetyTimer = setTimeout(", load_start, fixed = TRUE)
check(grepl("^\\s*clearTimeout\\(smtSafetyTimer\\);", load_done) && clear_at > 0 && set_at > clear_at,
      "www/app.js: smtLoadDone() clears smtSafetyTimer first, and smtLoadStart() clears it before setting it")
# The 90 s step rewrites the overlay's note and nothing put it back, so after one
# slow load every later load in the session opened with "Still working..." from
# its first second. smtLoadStart() now keeps the page's own note in data-base on
# its first run and puts it back on every start, before it sets the timer. This
# check fails on main dd8eb38.
note_keep <- regexpr("if (!note.dataset.base) note.dataset.base = note.textContent;", load_start, fixed = TRUE)
note_back <- regexpr("note.textContent = note.dataset.base;", load_start, fixed = TRUE)
check(grepl('var note = document.querySelector(".load-note");', load_start, fixed = TRUE) &&
        note_keep > 0 && note_back > note_keep && set_at > note_back,
      "www/app.js: smtLoadStart() puts the overlay's first note back before it sets the safety timer")
# The 90 s note said "You can close this and try again.", but the overlay has no
# control that closes it: it lifts by itself 5 s later. The note may offer to
# close the overlay only while the overlay in ui.R holds a button or link. This
# check fails on main 3bfea15.
late_step <- regmatches(load_start, regexpr(
  "smtSafetyTimer = setTimeout\\(function \\(\\) \\{[\\s\\S]*?\\}, 90000\\)", load_start, perl = TRUE))
late_note <- if (length(late_step) == 1L)
  regmatches(late_step, regexec('note\\.textContent = "([^"]*)"', late_step))[[1]][2] else NA_character_
find_overlay <- function(e) {
  if (!is.call(e)) return(NULL)
  if (identical(e[[1]], as.name("div")) && identical(e$id, "loadOverlay")) return(e)
  for (i in seq_along(e)[-1L]) {
    if (is_missing_arg(e[[i]])) next
    hit <- find_overlay(e[[i]])
    if (!is.null(hit)) return(hit)
  }
  NULL
}
overlay <- NULL
for (ex in parse("ui.R", keep.source = FALSE)) if (is.null(overlay)) overlay <- find_overlay(ex)
overlay_src <- paste(deparse(overlay), collapse = " ")
overlay_control <- grepl("actionButton|actionLink|tags\\$button|tags\\$a\\b|modalButton|onclick", overlay_src)
check(!is.na(late_note) && startsWith(late_note, "Still working.") && !is.null(overlay) &&
        (overlay_control || !grepl("\\b(close|dismiss|try again)\\b", late_note, ignore.case = TRUE)),
      "www/app.js: the overlay's 90 s note offers no way to close it, since the overlay in ui.R has no control that does")

# 6. Focus after a load (2026-12-06). Mosquito's hero-band focus with Water
#    Chemistry's guard. ingest() marks the load that opened a site with loadDone
#    list(ok = TRUE), sent from session$onFlushed() after the flush that renders
#    the hero; every other loadDone (refused, empty, failed, or a site that is
#    already open) sends list(), so it moves no focus. On ok the browser stops
#    any scroll still running and focuses #heroStats .hero-band (tabindex -1)
#    without scrolling while the band's top is on screen, unless the person is
#    already on a visible control outside the splash and the map popup. These
#    checks fail on main 5cee743; the browser measurement is in
#    docs/BUILD-TEST-HANDOFF.md (2026-12-06).
done_sends <- list()
walk_done <- function(e, fn, flushed) {
  if (!is.call(e)) return(invisible())
  if (identical(e[[1]], as.name("<-")) && length(e) == 3L && is.name(e[[2]]) && is_fun(e[[3]])) {
    walk_done(e[[3]][[3]], as.character(e[[2]]), FALSE)
    return(invisible())
  }
  if (on_session(e[[1]], "sendCustomMessage") && length(e) >= 2L && identical(e[[2]], "loadDone"))
    done_sends[[length(done_sends) + 1L]] <<- data.frame(
      fn = fn, flushed = flushed,
      payload = if (length(e) >= 3L) paste(deparse(e[[3]]), collapse = " ") else "<none>",
      stringsAsFactors = FALSE)
  inner <- flushed || on_session(e[[1]], "onFlushed")
  for (i in seq_along(e)[-1L]) if (!is_missing_arg(e[[i]])) walk_done(e[[i]], fn, inner)
}
for (ex in srv) walk_done(ex, "<top>", FALSE)
ds <- do.call(rbind, done_sends)
ok_sends <- if (is.null(ds)) NULL else ds[ds$payload == "list(ok = TRUE)", , drop = FALSE]
check(!is.null(ds) && nrow(ok_sends) == 1L && identical(ok_sends$fn, "ingest") && isTRUE(ok_sends$flushed) &&
        all(ds$payload[ds$payload != "list(ok = TRUE)"] == "list()"),
      "server.R: ingest()'s loadDone from session$onFlushed() carries ok = TRUE; every other loadDone (refused, empty, failed, already open) sends list()")
find_hero <- function(e) {
  if (!is.call(e)) return(NULL)
  if (identical(e[[1]], as.name("<-")) && length(e) == 3L && identical(e[[2]], quote(output$heroStats)))
    return(e[[3]])
  for (i in seq_along(e)[-1L]) {
    if (is_missing_arg(e[[i]])) next
    hit <- find_hero(e[[i]])
    if (!is.null(hit)) return(hit)
  }
  NULL
}
hero_def <- NULL
for (ex in srv) if (is.null(hero_def)) hero_def <- find_hero(ex)
hero_body <- if (is.call(hero_def) && identical(hero_def[[1]], as.name("renderUI"))) hero_def[[2]] else NULL
hero_last <- if (is.call(hero_body) && identical(hero_body[[1]], as.name("{"))) hero_body[[length(hero_body)]] else hero_body
check(is.call(hero_last) && identical(hero_last[[1]], as.name("div")) && identical(hero_last$class, "hero-band"),
      "server.R: output$heroStats renders the band as div(class = \"hero-band\"), the element that takes focus")
done_handler <- regmatches(js_nc, regexpr(
  'Shiny\\.addCustomMessageHandler\\("loadDone", function \\(msg\\) \\{[\\s\\S]*?\\n    \\}\\);', js_nc, perl = TRUE))
check(length(done_handler) == 1L &&
        grepl(paste0("^Shiny\\.addCustomMessageHandler\\(\"loadDone\", function \\(msg\\) \\{\\n",
                     "      smtLoadDone\\(\\);\\n",
                     "      if \\(msg && msg\\.ok\\) \\{\\n",
                     "        if \\(smtHeroFocusOff\\) smtHeroFocusOff\\(\\);\\n",
                     "        if \\(!smtFocusHeroBand\\(\\)\\) smtFocusHeroOnNextRender\\(\\);\\n",
                     "      \\}\\n    \\}\\);$"), done_handler, perl = TRUE) &&
        lengths(regmatches(js_nc, gregexpr("smtFocusHeroBand(", js_nc, fixed = TRUE))) == 2L,
      "www/app.js: the loadDone handler lifts the overlay, then focuses the hero band only when the server says ok; nothing else calls smtFocusHeroBand()")
focus_fn <- regmatches(js_nc, regexpr("function smtFocusHeroBand\\(\\) \\{[\\s\\S]*?\\n\\}", js_nc, perl = TRUE))
at <- function(s, x) regexpr(x, s, fixed = TRUE)[[1]]
guard_terms <- c("a !== document.body", "a !== document.documentElement", "a !== band",
                 "document.contains(a)", "a.getClientRects().length > 0",
                 'a.closest("#splash")', 'a.closest(".leaflet-popup")')
stop_scroll <- 'window.scrollTo({ top: window.scrollY, left: window.scrollX, behavior: "instant" });'
check(length(focus_fn) == 1L &&
        at(focus_fn, 'document.querySelector("#heroStats .hero-band")') > 0L &&
        all(vapply(guard_terms, function(x) at(focus_fn, x) > 0L, logical(1))) &&
        at(focus_fn, "if (inUse) return true;") > 0L &&
        at(focus_fn, stop_scroll) > 0L &&
        at(focus_fn, "if (inUse) return true;") < at(focus_fn, stop_scroll) &&
        at(focus_fn, stop_scroll) < at(focus_fn, "var top = band.getBoundingClientRect().top;") &&
        at(focus_fn, "var top = band.getBoundingClientRect().top;") < at(focus_fn, 'band.setAttribute("tabindex", "-1");') &&
        at(focus_fn, 'band.setAttribute("tabindex", "-1");') < at(focus_fn, "band.focus({ preventScroll: true })") &&
        at(focus_fn, "if (top < 0 || top >= window.innerHeight) window.scrollTo(0, 0);") >
          at(focus_fn, "band.focus({ preventScroll: true })"),
      "www/app.js: smtFocusHeroBand() leaves a person on a visible control outside the splash and the map popup, then stops any running scroll and focuses the band (tabindex -1) without scrolling while its top is on screen")
css <- paste(readLines("www/styles.css", warn = FALSE), collapse = "\n")
check(grepl("#heroStats .hero-band:focus-visible { outline: 3px solid var(--sky); outline-offset: 6px; border-radius: 8px; }",
            css, fixed = TRUE) &&
        grepl("#heroStats .hero-band:focus:not(:focus-visible) { outline: none; }", css, fixed = TRUE),
      "www/styles.css: the focused hero band shows the picker's focus ring to keyboard users and none to pointer users")

cat(sprintf("\nAll %d ready-signal checks passed.\n", passed))
