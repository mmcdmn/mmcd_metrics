parse_url_state <- function(raw) {
  if (is.null(raw) || !nzchar(raw)) return(list())
  as.list(shiny::parseQueryString(raw))
}

autorefresh_enabled <- function(state) {
  v <- state[["autorefresh"]]
  if (is.null(v) || length(v) == 0) return(FALSE)
  tolower(as.character(v)[1]) %in% c("true", "1", "yes", "on")
}

.url_as_logical <- function(v) {
  tolower(as.character(v)[1]) %in% c("true", "1", "yes", "on")
}

.serialize_input_value <- function(val, type) {
  if (is.null(val) || length(val) == 0) return(NULL)
  switch(type,
    checkbox     = if (isTRUE(val)) "true" else NULL,
    slider_range = paste(val, collapse = ","),
    daterange    = paste(as.character(val), collapse = ","),
    date         = as.character(val),
    selectize    = paste(as.character(val), collapse = ","),
    checkgroup   = paste(as.character(val), collapse = ","),
    as.character(val)[1]
  )
}

.apply_one_input <- function(session, id, type, value) {
  switch(
    type,
    select       = shiny::updateSelectInput(session, id, selected = value),
    selectize    = shiny::updateSelectizeInput(
      session, id,
      selected = trimws(strsplit(as.character(value), ",")[[1]])
    ),
    radio        = shiny::updateRadioButtons(session, id, selected = value),
    tab          = shiny::updateTabsetPanel(session, id, selected = value),
    checkbox     = shiny::updateCheckboxInput(session, id, value = .url_as_logical(value)),
    numeric      = shiny::updateNumericInput(session, id, value = suppressWarnings(as.numeric(value))),
    slider       = shiny::updateSliderInput(session, id, value = suppressWarnings(as.numeric(value))),
    slider_range = shiny::updateSliderInput(
      session, id,
      value = suppressWarnings(as.numeric(trimws(strsplit(as.character(value), ",")[[1]])))
    ),
    date         = shiny::updateDateInput(session, id, value = as.Date(value)),
    daterange    = {
      parts <- trimws(strsplit(as.character(value), ",")[[1]])
      shiny::updateDateRangeInput(session, id,
        start = as.Date(parts[1]),
        end   = if (length(parts) > 1) as.Date(parts[2]) else NULL)
    },
    checkgroup   = shiny::updateCheckboxGroupInput(
      session, id,
      selected = trimws(strsplit(as.character(value), ",")[[1]])
    ),
    text         = shiny::updateTextInput(session, id, value = value),
    shiny::updateSelectInput(session, id, selected = value)
  )
}

apply_url_state <- function(session, state, spec) {
  if (length(state) == 0 || length(spec) == 0) return(invisible(character(0)))
  applied <- character(0)
  for (key in names(spec)) {
    raw <- state[[key]]
    if (is.null(raw) || length(raw) == 0 || !nzchar(as.character(raw)[1])) next
    entry <- spec[[key]]
    input_id <- if (!is.null(entry$input)) entry$input else key
    type <- if (!is.null(entry$type)) entry$type else "select"
    value <- if (!is.null(entry$transform)) entry$transform(raw) else raw
    ok <- tryCatch({
      .apply_one_input(session, input_id, type, value)
      TRUE
    }, error = function(e) {
      warning(sprintf("[url_state] could not apply '%s' -> #%s: %s",
                      key, input_id, conditionMessage(e)))
      FALSE
    })
    if (isTRUE(ok)) applied <- c(applied, key)
  }
  invisible(applied)
}

trigger_deeplink_refresh <- function(session, input_id) {
  session$sendCustomMessage("mmcd_deeplink_refresh",
                            list(input_ids = as.list(as.character(input_id))))
}

observe_autorefresh <- function(input, session, refresh_input_id,
                                enabled = FALSE, interval_ms = 300000,
                                pause_input_id = "mmcd_autorefresh_pause") {
  if (!isTRUE(enabled)) return(invisible(NULL))
  if (is.null(interval_ms) || is.na(interval_ms) || interval_ms <= 0) return(invisible(NULL))
  first <- TRUE
  shiny::observe({
    if (isTRUE(input[[pause_input_id]])) return()
    shiny::invalidateLater(interval_ms, session)
    if (first) { first <<- FALSE; return() }
    session$sendCustomMessage("mmcd_autorefresh_click", list(input_id = refresh_input_id))
  })
  invisible(NULL)
}

autorefresh_indicator_ui <- function(interval_ms = 300000,
                                     pause_input_id = "mmcd_autorefresh_pause") {
  mins <- round(interval_ms / 60000, 1)
  shiny::div(
    class = "mmcd-autorefresh-bar",
    style = paste0(
      "display:flex;align-items:center;gap:10px;margin-bottom:10px;padding:6px 12px;",
      "background:#eef3fb;border:1px solid #d0daec;border-radius:6px;",
      "color:#2c5aa0;font-weight:600;"),
    shiny::icon("sync"),
    shiny::span(sprintf("Auto-refreshing every %s min", mins)),
    shiny::div(
      style = "margin-left:auto;",
      shiny::checkboxInput(pause_input_id, "Pause", value = FALSE)
    )
  )
}

build_deep_link_url <- function(base_path, params) {
  if (length(params) == 0) return(base_path)
  keep <- vapply(params, function(v) {
    !(is.null(v) || length(v) == 0 || !nzchar(paste(as.character(v), collapse = "")))
  }, logical(1))
  params <- params[keep]
  if (length(params) == 0) return(base_path)
  pieces <- vapply(names(params), function(k) {
    v <- paste(as.character(params[[k]]), collapse = ",")
    paste0(utils::URLencode(k, reserved = TRUE), "=", utils::URLencode(v, reserved = TRUE))
  }, character(1))
  paste0(base_path, "?", paste(pieces, collapse = "&"))
}

send_copy_link <- function(session, url) {
  session$sendCustomMessage("mmcd_copy_link", list(url = url))
}

expand_url_state <- function(state, expand_state = NULL) {
  if (is.null(expand_state)) return(state)
  out <- tryCatch(expand_state(state), error = function(e) {
    warning(sprintf("[url_state] expand_state failed: %s", conditionMessage(e)))
    NULL
  })
  if (is.list(out)) out else state
}

wire_deep_links <- function(input, output, session, spec,
                            refresh_for = function(state) "refresh",
                            autorefresh_interval_ms = 300000,
                            expand_state = NULL,
                            sync_url = TRUE) {
  applied_flag   <- shiny::reactiveVal(FALSE)
  reapplied_flag <- shiny::reactiveVal(FALSE)
  saved_state    <- shiny::reactiveVal(NULL)
  guard_expires  <- shiny::reactiveVal(0)

  shiny::observeEvent(input$mmcd_url_state_raw, {
    if (isTRUE(applied_flag())) return()
    applied_flag(TRUE)
    raw <- input$mmcd_url_state_raw
    if (is.null(raw) || !nzchar(raw) || raw == "?") return()
    state <- expand_url_state(parse_url_state(raw), expand_state)
    saved_state(state)
    apply_url_state(session, state, spec)
    if (length(state) > 0) guard_expires(as.numeric(Sys.time()) + 10)
    session$sendCustomMessage("mmcd_deeplink_reapply", list())
  })

  finalize <- function() {
    if (isTRUE(reapplied_flag())) return()
    reapplied_flag(TRUE)
    state <- saved_state()
    if (is.null(state)) state <- list()
    apply_url_state(session, state, spec)
    refresh_id <- tryCatch(refresh_for(state), error = function(e) "refresh")
    refresh_id <- refresh_id[!is.na(refresh_id) & nzchar(refresh_id)]
    if (length(refresh_id) > 0) trigger_deeplink_refresh(session, refresh_id)
    if (autorefresh_enabled(state) && length(refresh_id) > 0) {
      shiny::insertUI("body", where = "afterBegin",
                      ui = autorefresh_indicator_ui(autorefresh_interval_ms),
                      immediate = TRUE)
      observe_autorefresh(input, session, refresh_id[length(refresh_id)],
                          enabled = TRUE, interval_ms = autorefresh_interval_ms)
    }
  }
  shiny::observeEvent(input$mmcd_url_state_reapply, { finalize() })

  observe({
    exp <- guard_expires()
    if (exp <= 0 || as.numeric(Sys.time()) > exp) return()
    shiny::invalidateLater(500, session)
    state <- isolate(saved_state())
    if (is.null(state) || length(state) == 0) return()
    for (key in names(state)) {
      entry <- spec[[key]]
      if (is.null(entry)) next
      input_id <- if (!is.null(entry$input)) entry$input else key
      type <- if (!is.null(entry$type)) entry$type else "select"
      current_s <- .serialize_input_value(isolate(input[[input_id]]), type)
      if (!identical(current_s, state[[key]])) {
        .apply_one_input(session, input_id, type, state[[key]])
      }
    }
  })

  if (isTRUE(sync_url)) {
    last_qs <- shiny::reactiveVal("")
    observe({
      shiny::invalidateLater(1500, session)
      if (!isTRUE(isolate(applied_flag()))) return()
      exp <- isolate(guard_expires())
      if (exp > 0 && as.numeric(Sys.time()) <= exp) return()

      params <- list()
      for (key in names(spec)) {
        entry    <- spec[[key]]
        input_id <- if (!is.null(entry$input)) entry$input else key
        type     <- if (!is.null(entry$type))  entry$type  else "select"
        val      <- input[[input_id]]
        s        <- .serialize_input_value(val, type)
        if (!is.null(s) && nzchar(s)) params[[key]] <- s
      }

      if (length(params) > 0) {
        qs <- paste0("?", paste(
          vapply(names(params), function(k) {
            paste0(utils::URLencode(k, reserved = TRUE), "=",
                   utils::URLencode(params[[k]], reserved = TRUE))
          }, character(1)),
          collapse = "&"
        ))
      } else {
        qs <- "?"
      }
      if (!identical(qs, isolate(last_qs()))) {
        last_qs(qs)
        session$sendCustomMessage("mmcd_sync_url", list(qs = qs))
      }
    })
  }

  invisible(NULL)
}

url_state_js <- function() {
  shiny::tags$script(shiny::HTML("
    (function() {
      var sentUrlState = false, urlTimer = null;
      function sendUrlState() {
        if (sentUrlState) return;
        sentUrlState = true;
        var qs;
        try { qs = (window.top || window).location.search; }
        catch(e) { qs = window.location.search; }
        Shiny.setInputValue('mmcd_url_state_raw', qs || '', {priority: 'event'});
      }
      $(document).on('shiny:idle', function() {
        if (sentUrlState) return;
        clearTimeout(urlTimer);
        urlTimer = setTimeout(sendUrlState, 500);
      });
      setTimeout(sendUrlState, 5000);

      Shiny.addCustomMessageHandler('mmcd_deeplink_refresh', function(msg) {
        var ids = msg.input_ids || (msg.input_id ? [msg.input_id] : []);
        if (!ids.length) return;
        var i = 0, started = false;
        function clickWithRetry(id, tries) {
          var el = document.getElementById(id);
          if (el) { el.click(); return; }
          if (tries > 0) setTimeout(function(){ clickWithRetry(id, tries - 1); }, 250);
        }
        function next() {
          if (i >= ids.length) return;
          var id = ids[i]; i++;
          clickWithRetry(id, 8);
          if (i < ids.length) {
            $(document).one('shiny:idle', function() { setTimeout(next, 120); });
          }
        }
        function start() { if (started) return; started = true; next(); }
        $(document).one('shiny:idle', function() { setTimeout(start, 80); });
        setTimeout(start, 1800);
      });

      Shiny.addCustomMessageHandler('mmcd_deeplink_reapply', function(msg) {
        var done = false;
        function fire() {
          if (done) return; done = true;
          Shiny.setInputValue('mmcd_url_state_reapply', Date.now(), {priority: 'event'});
        }
        $(document).one('shiny:idle', function() { setTimeout(fire, 120); });
        setTimeout(fire, 1500);
      });

      Shiny.addCustomMessageHandler('mmcd_autorefresh_click', function(msg) {
        var el = document.getElementById(msg.input_id);
        if (el) el.click();
      });

      Shiny.addCustomMessageHandler('mmcd_copy_link', function(msg) {
        if (navigator.clipboard && navigator.clipboard.writeText) {
          navigator.clipboard.writeText(msg.url);
        }
      });

      Shiny.addCustomMessageHandler('mmcd_sync_url', function(msg) {
        try {
          var w = window.top || window;
          w.history.replaceState(null, '', w.location.pathname + msg.qs);
        } catch(e) {
          window.history.replaceState(null, '', window.location.pathname + msg.qs);
        }
      });
    })();
  "))
}
