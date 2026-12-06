# An observer that sets a value an output reads must run before the outputs.
#
# Shiny 1.14's browser refuses a whole update ("Shiny server has sent a value
# for the output 'X', but the output is in an unexpected state of:
# 'invalidated'") when, in one flush, an output that reads the value beside the
# observer's own trigger runs first, the observer then sets the value, and the
# output was reported hidden in the same client message. Every output runs at
# priority 0, so the fix is priority = 100 on the observer. Water Chemistry
# shipped this bug: 4 of 4 phone first sessions kept the old site on screen.
#
#   Rscript --vanilla ci/setter-priority.R [app-dir]    (ci/parse.R runs it)
#
# It parses, with base R only, the R files ci/app.conf publishes (APP_FILES;
# without an app.conf, *.R and R/**) and flags an observer when all of these hold:
#   1. it is observe(), observeEvent() or bindEvent(observe());
#   2. its priority is absent, 0 or below, or not a number this check can read
#      (a literal, or a name assigned one literal and nothing else in these files);
#   3. it sets a reactiveVal, x(value), or a reactiveValues field, rv$x <- or
#      rv[["x"]] <-, itself or in a function defined in these files that it calls;
#   4. an output$x <- render...() reads that value and one of the observer's
#      triggers (observeEvent: its event expression; observe: what its body reads
#      outside isolate(); bindEvent: its events).
# Reads are followed to any depth through reactive(), eventReactive() (its event
# only), bindEvent(), bindCache() and functions defined in these files.
# Not counted: downloadHandler outputs (their filename and content functions are
# not dependencies of the output), outputs set to suspendWhenHidden = FALSE by
# outputOptions() (never suspended, so they rerun), reads inside isolate(), and
# sets inside session$onFlushed(), later(), shinyjs::delay() and the other
# callbacks that run after the flush.
# Not seen: a value reached through another name (a function argument, a list,
# an environment), a function passed by name (lapply(x, f), do.call()),
# input[[id]] with a computed id, debounce() and throttle() (they invalidate in a
# later flush), and an output that reads the value beside a different source
# that changes in the same flush (two values one load sets).
#
# A real exception goes in ci/setter-priority.allow (it belongs to the app),
# one line each, copied from what this check prints:
#   <file> | <trigger> | <reason>

local({
  args <- commandArgs(trailingOnly = TRUE)
  root <- normalizePath(if (length(args)) args[[1]] else ".", mustWork = TRUE)
  in_ci <- identical(Sys.getenv("GITHUB_ACTIONS"), "true")

  # -- which files ----------------------------------------------------------------
  patterns <- c("*.R", "R/**")
  conf <- file.path(root, "ci", "app.conf")
  if (file.exists(conf)) {
    line <- grep("^APP_FILES=", readLines(conf, warn = FALSE), value = TRUE)
    if (length(line)) patterns <- strsplit(trimws(sub("^([\"'])(.*)\\1$", "\\2", trimws(sub("^APP_FILES=", "", line[[1]])))), "[[:space:]]+")[[1]]
  }
  # The glob ci/manifest.mjs uses: * stays inside one folder, ** matches any depth.
  glob_re <- function(p) {
    segs <- vapply(strsplit(p, "/", fixed = TRUE)[[1]], function(s) {
      if (s == "**") return(".*")
      gsub("*", "[^/]*", gsub("([.+?^${}()|\\[\\]\\\\])", "\\\\\\1", s, perl = TRUE), fixed = TRUE)
    }, "")
    paste0("^", paste(segs, collapse = "/"), "$")
  }
  all_r <- list.files(root, pattern = "\\.[Rr]$", recursive = TRUE)
  all_r <- all_r[!grepl("(^|/)(\\.|node_modules/)", all_r)]
  keep <- Reduce(`|`, lapply(patterns, function(p) grepl(glob_re(p), all_r, perl = TRUE)), logical(length(all_r)))
  files <- sort(all_r[keep])
  if (!length(files)) {
    cat("setter-priority: no R files match APP_FILES in ci/app.conf\n")
    quit(status = 2)
  }

  # -- small helpers ----------------------------------------------------------------
  fun_name <- function(e) {
    h <- e[[1]]
    if (is.symbol(h)) return(as.character(h))
    if (is.call(h) && length(h) == 3 && is.symbol(h[[1]]) && as.character(h[[1]]) %in% c("::", ":::", "$") &&
        is.symbol(h[[3]])) return(as.character(h[[3]]))
    ""
  }
  plain_call <- function(e) is.symbol(e[[1]]) ||
    (is.call(e[[1]]) && is.symbol(e[[1]][[1]]) && as.character(e[[1]][[1]]) %in% c("::", ":::"))
  is_missing <- function(a) is.symbol(a) && !nzchar(as.character(a))
  is_fn <- function(e) is.call(e) && identical(e[[1]], as.name("function"))
  one_line <- function(e) gsub("[[:space:]]+", " ", paste(deparse(e, width.cutoff = 500L), collapse = " "))
  # magrittr: lhs %>% f(args) is f(lhs, args); parse() already rewrites the native pipe
  norm <- function(e) {
    if (is.call(e) && fun_name(e) == "%>%" && length(e) == 3 && is.call(e[[3]]))
      e <- as.call(c(e[[3]][[1]], norm(e[[2]]), as.list(e[[3]])[-1]))
    e
  }
  # Arguments matched as the function would match them, without loading shiny.
  STUB <- list(
    observeEvent = function(eventExpr, handlerExpr, event.env, event.quoted, handler.env, handler.quoted, ...,
                            label, suspended, priority, domain, autoDestroy, ignoreNULL, ignoreInit, once) NULL,
    observe = function(x, env, quoted, ..., label, suspended, priority, domain, autoDestroy, ..stacktraceon) NULL,
    reactive = function(x, env, quoted, ..., label, domain, ..stacktraceon) NULL,
    eventReactive = function(eventExpr, valueExpr, event.env, event.quoted, value.env, value.quoted, ...,
                             label, domain, ignoreNULL, ignoreInit) NULL,
    bindEvent = function(x, ..., ignoreNULL, ignoreInit, once, label) NULL,
    bindCache = function(x, ..., cache) NULL)
  margs <- function(kind, e) tryCatch(as.list(match.call(STUB[[kind]], e))[-1], error = function(x) NULL)
  dots <- function(a, kind) a[!names(a) %in% names(formals(STUB[[kind]]))]
  is_bound_observe <- function(e) is.call(e) && fun_name(e) == "bindEvent" && length(e) >= 2 &&
    is.call(norm(e[[2]])) && fun_name(norm(e[[2]])) == "observe"
  is_output_lhs <- function(l) is.call(l) && length(l) == 3 && as.character(l[[1]]) %in% c("$", "[[") &&
    identical(l[[2]], as.name("output"))
  REACTIVE_KINDS <- c("reactive", "eventReactive", "bindEvent", "bindCache", "debounce", "throttle",
                      "reactivePoll", "reactiveFileReader", "reactiveTimer")
  # Callbacks that run after the flush: a value set there cannot meet the refused update.
  AFTER_FLUSH <- c("onFlushed", "onFlush", "later", "delay", "onSessionEnded", "onStop", "onBookmark",
                   "onBookmarked", "onRestore", "onRestored", "onUnhandledError")
  lit <- function(e) {
    if (is.numeric(e) && length(e) == 1) return(as.numeric(e))
    if (is.call(e) && length(e) == 2 && fun_name(e) %in% c("-", "+", "(") && is.numeric(e[[2]]) && length(e[[2]]) == 1)
      return(if (fun_name(e) == "-") -as.numeric(e[[2]]) else as.numeric(e[[2]]))
    NULL
  }

  # -- one pass over every call: definitions, observers, outputs ------------------
  rvals <- character(); rvs <- character(); funs <- list(); reacts <- list()
  lits <- list(); nonlit <- character()
  observers <- list(); outputs <- list(); always_on <- character()
  visit <- function(e, file, line) {
    e <- norm(e)
    f <- fun_name(e)
    if (f %in% c("<-", "=", "<<-") && length(e) == 3) {
      l <- e[[2]]; r <- norm(e[[3]])
      if (is.symbol(l)) {
        nm <- as.character(l); rf <- if (is.call(r)) fun_name(r) else ""
        v <- lit(r)
        if (is.null(v)) nonlit <<- union(nonlit, nm) else lits[[nm]] <<- unique(c(lits[[nm]], v))
        if (rf == "reactiveVal") rvals <<- union(rvals, nm)
        else if (rf == "reactiveValues") rvs <<- union(rvs, nm)
        else if (is_fn(r)) funs[[nm]] <<- c(funs[[nm]], list(r[[3]]))
        else if (rf %in% REACTIVE_KINDS && !is_bound_observe(r)) reacts[[nm]] <<- c(reacts[[nm]], list(r))
      } else if (is_output_lhs(l)) {
        nm <- if (is.symbol(l[[3]]) || is.character(l[[3]])) as.character(l[[3]]) else paste0("[[", one_line(l[[3]]), "]]")
        outputs[[length(outputs) + 1]] <<- list(name = nm, file = file, line = line, rhs = r)
      }
    }
    if (f == "outputOptions") {
      a <- as.list(e)[-1]
      pos <- if (is.null(names(a))) a else a[!nzchar(names(a))]
      if (isFALSE(a[["suspendWhenHidden"]]) && length(pos) >= 2 && is.character(pos[[2]]))
        always_on <<- union(always_on, pos[[2]])
    }
    ob <- NULL
    if (f == "observeEvent") {
      a <- margs("observeEvent", e)
      if (!is.null(a$eventExpr))
        ob <- list(kind = "observeEvent", trigger = list(a$eventExpr), body = a$handlerExpr,
                   priority = a$priority, text = one_line(a$eventExpr))
    } else if (f == "observe") {
      a <- margs("observe", e)
      if (!is.null(a$x)) ob <- list(kind = "observe", trigger = NULL, body = a$x, priority = a$priority)
    } else if (is_bound_observe(e)) {
      ev <- dots(margs("bindEvent", e), "bindEvent"); a <- margs("observe", norm(e[[2]]))
      if (!is.null(a$x)) ob <- list(kind = "bindEvent", trigger = ev, body = a$x, priority = a$priority,
                                    text = paste0("bindEvent(", paste(vapply(ev, one_line, ""), collapse = ", "), ")"))
    }
    if (!is.null(ob)) observers[[length(observers) + 1]] <<- c(ob, list(file = file, line = line))
  }
  walk <- function(e, file, line) {
    if (!is.call(e)) return(invisible())
    visit(e, file, line)
    sr <- attr(e, "srcref")
    parts <- as.list(e)
    # bindEvent(observe(...)) is one observer: walk inside the inner observe() without counting it again
    if (is_bound_observe(norm(e))) { n <- norm(e); parts <- c(as.list(n)[-2], as.list(n[[2]])[-1]); sr <- NULL }
    for (i in seq_along(parts)) {
      if (i == 1 || is_missing(parts[[i]]) || (is_fn(e) && i == 4)) next
      walk(parts[[i]], file, if (!is.null(sr) && length(sr) >= i) sr[[i]][1] else line)
    }
  }
  for (f in files) {
    ex <- tryCatch(parse(file.path(root, f), keep.source = TRUE, encoding = "UTF-8"), error = function(x) x)
    if (inherits(ex, "error")) {
      cat(sprintf("setter-priority: %s does not parse: %s\n", f, conditionMessage(ex)))
      quit(status = 2)
    }
    srs <- attr(ex, "srcref")
    for (i in seq_along(ex)) walk(ex[[i]], f, if (!is.null(srs)) srs[[i]][1] else NA_integer_)
  }
  consts <- lits[vapply(lits, length, 1L) == 1L & !names(lits) %in% nonlit]

  # -- what an expression reads and sets -----------------------------------------------
  # reads: input$x, rv$x, clientData$x, x() for a reactiveVal; sets: rv$x, x() for a
  # reactiveVal; calls: R:<reactive>, F:<function>, FI:<function inside isolate(),
  # followed for its sets only>.
  token <- function(e) {
    if (!(is.call(e) && length(e) == 3 && is.symbol(e[[1]]) && as.character(e[[1]]) %in% c("$", "[["))) return(NULL)
    key <- e[[3]]
    fld <- if (is.symbol(key) || (is.character(key) && length(key) == 1)) as.character(key) else NA
    if (identical(e[[2]], quote(session$clientData))) return(if (is.na(fld)) "" else paste0("clientData$", fld))
    if (!is.symbol(e[[2]])) return(NULL)
    obj <- as.character(e[[2]])
    if (obj == "input") return(if (is.na(fld)) "" else paste0("input$", fld))
    if (obj %in% rvs) return(paste0(obj, "$", if (is.na(fld)) "*" else fld))
    NULL
  }
  set_target <- function(l) {
    t <- token(l)
    if (!is.null(t) && nzchar(t) && !grepl("^(input|clientData)\\$", t)) return(t)
    if (is.call(l) && length(l) >= 2) return(set_target(l[[2]]))
    NULL
  }
  direct <- function(e) {
    reads <- character(); sets <- character(); calls <- character()
    # by index: a for loop over the arguments would bind an empty one (x[, 1]) and fail
    rec_args <- function(e, from, iso) {
      p <- as.list(e)
      if (length(p) >= from) for (i in from:length(p)) if (!is_missing(p[[i]])) rec(p[[i]], iso)
    }
    rec <- function(e, iso) {
      if (!is.call(e)) return(invisible())
      e <- norm(e); f <- fun_name(e)
      # an observer, reactive or download defined in here runs on its own, later
      if (f %in% c("observe", "observeEvent", "reactive", "eventReactive", "downloadHandler", AFTER_FLUSH) ||
          is_bound_observe(e)) return(invisible())
      if (f == "isolate") { rec_args(e, 2, TRUE); return(invisible()) }
      if (is_fn(e)) { rec(e[[3]], iso); return(invisible()) }
      if (f %in% c("<-", "=", "<<-") && length(e) == 3) {
        l <- e[[2]]
        # an output or a function defined in here is followed where it is used
        if (is_output_lhs(l) || (is.symbol(l) && is_fn(norm(e[[3]])))) return(invisible())
        t <- set_target(l)
        if (!is.null(t)) sets <<- c(sets, t)
        if (is.call(l)) rec_args(l, 3, iso)
        rec(e[[3]], iso)
        return(invisible())
      }
      t <- token(e)
      if (!is.null(t)) {
        if (nzchar(t) && !iso) reads <<- c(reads, t)
        if (as.character(e[[1]]) == "[[") rec(e[[3]], iso)
        return(invisible())
      }
      if (plain_call(e)) {
        nm <- fun_name(e)
        if (nm %in% rvals) {
          if (length(e) == 1) { if (!iso) reads <<- c(reads, paste0(nm, "()")) } else sets <<- c(sets, paste0(nm, "()"))
        }
        if (nm %in% names(reacts) && length(e) == 1 && !iso) calls <<- c(calls, paste0("R:", nm))
        if (nm %in% names(funs)) calls <<- c(calls, paste0(if (iso) "FI:" else "F:", nm))
      }
      rec_args(e, 2, iso)
    }
    rec(e, FALSE)
    list(reads = unique(reads), sets = unique(sets), calls = unique(calls))
  }
  merge_d <- function(ds) list(reads = unique(unlist(lapply(ds, `[[`, "reads"))),
                               sets = unique(unlist(lapply(ds, `[[`, "sets"))),
                               calls = unique(unlist(lapply(ds, `[[`, "calls"))))
  # What a reactive depends on, by how it was made.
  react_deps <- function(r) {
    r <- norm(r); f <- fun_name(r)
    if (f %in% c("reactive", "eventReactive", "bindEvent", "bindCache")) a <- margs(f, r) else a <- NULL
    if (is.null(a)) return(direct(NULL))      # debounce(), throttle() and the timers: a later flush
    if (f == "reactive") return(direct(a$x))
    if (f == "eventReactive") return(direct(a$eventExpr))
    if (f == "bindEvent") return(merge_d(lapply(dots(a, f), direct)))
    merge_d(c(list(react_deps(a$x)), lapply(dots(a, f), direct)))   # bindCache: the body and its keys
  }
  node <- list()
  for (nm in names(reacts)) node[[paste0("R:", nm)]] <- merge_d(lapply(reacts[[nm]], react_deps))
  for (nm in names(funs)) node[[paste0("F:", nm)]] <- merge_d(lapply(funs[[nm]], direct))
  follow <- function(d, take, skip) {
    out <- d[[take]]; seen <- character(); todo <- d$calls
    while (length(todo)) {
      k <- todo[[1]]; todo <- todo[-1]
      if (startsWith(k, skip) || k %in% seen) next
      seen <- c(seen, k)
      nd <- node[[sub("^FI:", "F:", k)]]
      if (is.null(nd)) next
      out <- union(out, nd[[take]])
      todo <- c(todo, nd$calls)
    }
    out
  }
  reads_of <- function(d) follow(d, "reads", "FI:")   # through reactives and functions
  sets_of <- function(d) follow(d, "sets", "R:")      # through functions, isolated or not
  # rv$* (a computed field) meets every field of rv
  meets <- function(a, b) {
    if (!length(a) || !length(b)) return(character())
    wild <- function(x, y) endsWith(x, "$*") & startsWith(y, sub("\\*$", "", x))
    a[vapply(a, function(x) any(x == b | wild(x, b) | wild(b, x)), TRUE)]
  }
  prio <- function(e) {
    if (is.null(e)) return(0)
    v <- lit(e)
    if (!is.null(v)) return(v)
    if (is.symbol(e) && !is.null(consts[[as.character(e)]])) return(consts[[as.character(e)]])
    NA_real_
  }

  # -- outputs and observers ------------------------------------------------------------
  out_reads <- lapply(outputs, function(o) {
    r <- o$rhs; f <- if (is.call(r)) fun_name(r) else ""
    if (f == "downloadHandler" || o$name %in% always_on) return(character())
    if (f == "bindEvent") return(reads_of(merge_d(lapply(dots(margs(f, r), f), direct))))
    reads_of(direct(r))
  })
  findings <- list()
  for (ob in observers) {
    p <- prio(ob$priority)
    if (!is.na(p) && p > 0) next
    sets <- sets_of(direct(ob$body))
    if (!length(sets)) next
    trig <- if (ob$kind == "observe") reads_of(direct(ob$body)) else reads_of(merge_d(lapply(ob$trigger, direct)))
    if (!length(trig)) next
    hit <- character(); vals <- character()
    for (j in seq_along(outputs)) {
      v <- meets(sets, out_reads[[j]])
      if (length(v) && length(meets(trig, out_reads[[j]]))) {
        hit <- c(hit, sprintf("%s (%s:%s)", outputs[[j]]$name, outputs[[j]]$file, outputs[[j]]$line))
        vals <- union(vals, v)
      }
    }
    if (!length(hit)) next
    text <- if (ob$kind == "observe") paste0("observe(", paste(sort(trig), collapse = ", "), ")") else ob$text
    findings[[length(findings) + 1]] <- list(file = ob$file, line = ob$line, kind = ob$kind, trigger = text,
      priority = if (is.na(p)) one_line(ob$priority) else format(p), unknown = is.na(p), values = vals, outputs = hit)
  }

  # -- the allow list ------------------------------------------------------------------------
  problems <- character(); allowed <- 0L
  allow_path <- file.path(root, "ci", "setter-priority.allow")
  if (file.exists(allow_path)) {
    lines <- readLines(allow_path, warn = FALSE)
    squash <- function(s) gsub("[[:space:]]+", " ", trimws(s))
    used <- rep(FALSE, length(findings))
    for (i in seq_along(lines)) {
      s <- trimws(lines[[i]])
      if (!nzchar(s) || startsWith(s, "#")) next
      m <- regmatches(s, regexec("^(.*?)\\s+\\|\\s+(.*)\\s+\\|\\s+(.*)$", s, perl = TRUE))[[1]]
      if (length(m) != 4 || !all(nzchar(trimws(m[2:4])))) {
        problems <- c(problems, sprintf("ci/setter-priority.allow line %d: an entry is <file> | <trigger> | <reason>, and the reason is required", i))
        next
      }
      k <- which(vapply(findings, function(x) x$file == trimws(m[2]) && squash(x$trigger) == squash(m[3]), TRUE))
      if (!length(k)) {
        problems <- c(problems, sprintf("ci/setter-priority.allow line %d: nothing this check flags matches %s | %s; delete the line", i, trimws(m[2]), trimws(m[3])))
        next
      }
      used[k] <- TRUE
    }
    allowed <- sum(used)
    findings <- findings[!used]
  }

  # -- report ----------------------------------------------------------------------------------
  for (x in findings) {
    why <- if (x$unknown) sprintf("its priority (%s) is not a number this check can read", x$priority)
           else sprintf("it runs at priority %s", x$priority)
    fix <- if (x$unknown) "write the priority as a number above 0, priority = 100" else "add priority = 100 to this observer"
    if (in_ci) cat(sprintf("::error file=%s,line=%s::%s sets %s, which %s read beside its trigger, and %s. Fix: %s.\n",
                           x$file, x$line, x$kind, paste(x$values, collapse = ", "),
                           paste(sub(" .*", "", x$outputs), collapse = ", "), why, fix))
    cat(sprintf("%s:%s  %s, trigger: %s\n", x$file, x$line, x$kind, x$trigger))
    cat(sprintf("  sets %s, and %s\n", paste(x$values, collapse = ", "), why))
    cat(sprintf("  outputs that read it beside the trigger: %s\n", paste(x$outputs, collapse = ", ")))
    cat(sprintf("  fix: %s\n", fix))
  }
  for (p in problems) cat(if (in_ci) "::error file=ci/setter-priority.allow::" else "", p, "\n", sep = "")
  if (length(findings)) {
    n <- length(findings)
    cat(sprintf(paste(
      "\n%d observer%s set%s a value that outputs read beside the observer's own trigger, at priority 0 or below.",
      "When such an output runs first and was hidden in the same message, Shiny's browser refuses the whole",
      "update and the page keeps the old site. Outputs run at priority 0, so an observer at priority 100 runs",
      "before them. A real exception goes in ci/setter-priority.allow as <file> | <trigger> | <reason>.\n"),
      n, if (n == 1) "" else "s", if (n == 1) "s" else ""))
  }
  if (length(findings) || length(problems)) quit(status = 1)
  cat(sprintf("setters ok: %d observers in %d R files; each one that sets a value outputs read beside its trigger runs before them%s\n",
              length(observers), length(files), if (allowed) sprintf(" (%d allowed in ci/setter-priority.allow)", allowed) else ""))
})
