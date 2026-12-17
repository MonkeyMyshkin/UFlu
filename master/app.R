# SPDX-License-Identifier: GPL-3.0-or-later
# UFlu master app — Phase 0 spike: open a class session on the relay, show the
# join screen (QR + typed code + link), and collect results as they arrive.
library(shiny)
library(bslib)

CLIENT_URL <- Sys.getenv("UFLU_CLIENT_URL", "https://monkeymyshkin.github.io/UFlu/")
SCENARIO   <- "uflu-cambridge"
POLL_MS    <- 2000

db_init()

ui <- page_navbar(
  title = "UFlu master (Phase 0)",
  nav_panel("Session",
    layout_sidebar(
      sidebar = sidebar(
        actionButton("start", "Start new session", class = "btn-primary"),
        actionButton("stop", "Close session"),
        hr(),
        uiOutput("status")
      ),
      card(full_screen = TRUE, card_header("Join the outbreak"), uiOutput("join_screen"))
    )
  ),
  nav_panel("Submissions",
    card(card_header(textOutput("counts", inline = TRUE)), tableOutput("subs"))
  )
)

server <- function(input, output, session) {
  sess <- reactiveVal(NULL)
  sync_error <- reactiveVal(NULL)

  observeEvent(input$start, {
    old <- sess()
    if (!is.null(old)) relay_close(old$code)
    code <- new_session_code()
    ok <- tryCatch({ relay_open(code, SCENARIO); TRUE },
                   error = function(e) { showNotification(conditionMessage(e), type = "error", duration = NULL); FALSE })
    if (!ok) return()
    con <- db_connect(); on.exit(DBI::dbDisconnect(con))
    DBI::dbExecute(con, "INSERT INTO sessions (code, scenario, created_at) VALUES (?, ?, ?)",
                   params = list(code, SCENARIO, now_utc()))
    sess(list(code = code, link = client_link(CLIENT_URL, code)))
  })

  observeEvent(input$stop, {
    s <- sess(); req(s)
    relay_sync(s$code)   # collect anything outstanding before closing
    relay_close(s$code)
    con <- db_connect(); on.exit(DBI::dbDisconnect(con))
    DBI::dbExecute(con, "UPDATE sessions SET closed_at = ? WHERE code = ?", params = list(now_utc(), s$code))
    sess(NULL)
  })

  session$onSessionEnded(function() {
    s <- isolate(sess())
    if (!is.null(s)) relay_close(s$code)
  })

  # Poll the relay while a session is open; results land in local SQLite.
  observe({
    s <- sess(); req(s)
    invalidateLater(POLL_MS)
    err <- tryCatch({ relay_sync(s$code); NULL }, error = function(e) conditionMessage(e))
    sync_error(err)
  })

  local_data <- reactivePoll(1000, session,
    checkFunc = function() {
      con <- db_connect(); on.exit(DBI::dbDisconnect(con))
      DBI::dbGetQuery(con, "SELECT (SELECT COUNT(*) FROM submissions) || '-' ||
                                   (SELECT COALESCE(SUM(n), 0) FROM joins_count) AS k")$k
    },
    valueFunc = function() {
      con <- db_connect(); on.exit(DBI::dbDisconnect(con))
      list(subs = DBI::dbGetQuery(con, "SELECT id, session, nickname, received_at, payload FROM submissions ORDER BY id DESC"),
           joins = DBI::dbGetQuery(con, "SELECT session, n FROM joins_count"))
    })

  output$status <- renderUI({
    s <- sess()
    if (is.null(s)) return(p("No open session."))
    tagList(
      p(strong("Code: "), code(s$code)),
      p(strong("Relay: "), if (is.null(sync_error())) "connected ✓" else span(class = "text-danger", "error: ", sync_error())),
      tags$button(class = "btn btn-outline-secondary btn-sm",
                  onclick = sprintf("navigator.clipboard.writeText('%s'); this.innerText='Copied ✓'", s$link),
                  "Copy student link"),
      p(tags$small(s$link))
    )
  })

  output$join_screen <- renderUI({
    s <- sess()
    if (is.null(s)) return(p("Start a session to show the join screen."))
    relay <- sub("^https://", "", relay_config()$url)
    layout_columns(col_widths = breakpoints(sm = 12, lg = c(5, 7)),
      div(plotOutput("qr", height = "360px"), p(class = "text-center", "Scan with your phone camera")),
      div(style = "font-size:1.6rem",
          p("Go to ", strong(sub("^https://", "", sub("/$", "", CLIENT_URL)))),
          p("and enter"),
          p(style = "font-family:monospace;font-size:3.5rem;letter-spacing:0.4em;font-weight:700", s$code),
          p(class = "text-muted", style = "font-size:1rem", "or go to ", relay, "/", s$code),
          p(class = "text-muted", style = "font-size:1rem", "or open the link posted in Moodle/Teams"),
          p(textOutput("joined", inline = TRUE)))
    )
  })

  output$qr <- renderPlot({
    s <- sess(); req(s)
    par(mar = c(0, 0, 0, 0))
    plot(qrcode::qr_code(s$link, ecl = "M"))
  })

  output$joined <- renderText({
    s <- sess(); req(s)
    j <- local_data()$joins
    n <- if (s$code %in% j$session) j$n[j$session == s$code] else 0
    paste(n, "joined")
  })

  output$counts <- renderText(paste(nrow(local_data()$subs), "submissions"))

  output$subs <- renderTable({
    d <- local_data()$subs
    if (!nrow(d)) return(data.frame(message = "No submissions yet"))
    parsed <- lapply(d$payload, function(x) tryCatch(jsonlite::fromJSON(x), error = function(e) list()))
    get <- function(f) vapply(parsed, function(p) { v <- f(p); if (is.null(v)) NA_character_ else as.character(v)[1] }, "")
    data.frame(
      id = d$id, session = d$session, nickname = d$nickname, received = d$received_at,
      checksum = get(function(p) p$info$checksum),
      matches_native = get(function(p) if (is.null(p$info$checksum)) NULL else p$info$checksum == 827623),
      r = get(function(p) p$info$r_version),
      platform = get(function(p) p$info$platform),
      load_s = get(function(p) if (is.null(p$load_ms)) NULL else round(p$load_ms / 1000, 1)),
      join = get(function(p) p$join_route),
      device = substr(get(function(p) p$user_agent), 1, 70)
    )
  })
}

shinyApp(ui, server)
