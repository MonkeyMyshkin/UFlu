# SPDX-License-Identifier: GPL-3.0-or-later
# UFlu master app: the instructor's side. Runs as ordinary (native) Shiny on
# the instructor's laptop:
#   shiny::runApp("master")
# Opens class sessions on the relay, shows the join screen, collects results
# as they arrive, and shows class views, the "call on a student" picker,
# exemplar strategies replicated many times, and replays of single games.
library(shiny)
library(bslib)
library(uflusim)

for (f in list.files("R", pattern = "[.]R$", full.names = TRUE)) source(f, local = TRUE)
source(file.path("..", "client", "R", "plot.R"), local = TRUE)   # plot_game(), shared with the student app

CLIENT_URL <- Sys.getenv("UFLU_CLIENT_URL", "https://monkeymyshkin.github.io/UFlu/")
SCEN_ROOT  <- normalizePath(Sys.getenv("UFLU_SCENARIOS", file.path("..", "scenarios")))
POLL_MS    <- as.integer(Sys.getenv("UFLU_POLL_MS", "2000"))

SCEN_LIST <- list_scenarios(SCEN_ROOT)
SCENARIOS <- stats::setNames(lapply(SCEN_LIST$dir, read_scenario), SCEN_LIST$id)
BY_HASH   <- stats::setNames(SCENARIOS, vapply(SCENARIOS, `[[`, "", "hash"))
addResourcePath("scen", SCEN_ROOT)
addResourcePath("clientwww", normalizePath(file.path("..", "client", "www")))

db_init()

is_relay_code <- function(code) grepl(CODE_REGEX, code %||% "")

# ---- UI --------------------------------------------------------------------

css <- "
.uflu-code { font-family: ui-monospace, Menlo, Consolas, monospace; font-size: clamp(3rem, 7vw, 6.5rem);
  letter-spacing: .35em; font-weight: 700; line-height: 1.1; margin: .2em 0; }
.uflu-join { font-size: clamp(1.1rem, 1.8vw, 1.7rem); }
.uflu-join .muted { color: #555; font-size: .75em; }
.uflu-counts { font-size: clamp(1.2rem, 2vw, 2rem); font-weight: 600; }
.uflu-big-name { font-size: clamp(2.5rem, 6vw, 5rem); font-weight: 700; color: #D55E00; line-height: 1.1; }
.uflu-selected { background: #fff4ec; border-left: 4px solid #D55E00; padding: .5rem .75rem; border-radius: .25rem; }
.uflu-flag { color: #8a5300; }
.navbar .uflu-status { font-size: .95rem; }
"

ui <- page_navbar(
  title = "UFlu \u00b7 instructor", id = "nav", window_title = "UFlu instructor",
  fillable = FALSE,   # cards grow with their plots (the timeline gets taller with the class)
  theme = bs_theme(version = 5, primary = "#0072B2", "navbar-bg" = "#1d2733"),
  header = tags$head(tags$style(HTML(css)), tags$link(rel = "icon", type = "image/png", href = "clientwww/favicon.png")),
  nav_panel("Join", value = "join",
    layout_sidebar(
      sidebar = sidebar(width = 330,
        selectInput("scenario", "Scenario", stats::setNames(SCEN_LIST$id, paste0(SCEN_LIST$title, " (v", SCEN_LIST$version, ")"))),
        actionButton("new_session", "Start a new class", class = "btn-primary w-100", icon = icon("play")),
        uiOutput("session_box"),
        hr(),
        textAreaInput("paste_code", "Paste a student\u2019s results code", rows = 3, placeholder = "UFLU1.\u2026"),
        actionButton("add_code", "Add results", class = "btn-outline-primary btn-sm")
      ),
      card(full_screen = TRUE, card_body(uiOutput("join_screen")))
    )
  ),
  nav_panel("Class", value = "class",
    div(class = "d-flex flex-wrap gap-4 align-items-center mb-2",
      radioButtons("which_games", NULL, inline = TRUE,
                   c("All games" = "all", "Each student\u2019s first game" = "first", "Each student\u2019s latest game" = "latest")),
      checkboxInput("show_ex", "Show exemplar strategies", TRUE),
      uiOutput("class_counts", inline = TRUE)),
    uiOutput("selected_banner"),
    navset_card_tab(id = "class_tab",
      nav_panel("Deaths vs cost",
        plotOutput("scatter", height = "600px", click = "scatter_click"),
        p(class = "text-muted small mb-0", "Click a point to select that game. Log scales. Faint clouds: each exemplar strategy replayed many times; diamonds: their medians.")),
      nav_panel("Epidemic curves",
        radioButtons("curve_what", NULL, inline = TRUE,
                     c("Reported cases" = "reported_cases", "True cases" = "true_cases", "Deaths" = "deaths")),
        plotOutput("curves", height = "560px")),
      nav_panel("Who did what, when",
        plotOutput("timeline", click = "timeline_click", height = "auto"),
        p(class = "text-muted small mb-0", "One row per game, sorted by policy. Click a row to select it.")),
      nav_panel("Spread of outcomes", plotOutput("dists", height = "430px")),
      nav_panel("Table",
        div(class = "mb-2", downloadButton("csv", "Download CSV", class = "btn-sm")),
        DT::DTOutput("table"))
    )
  ),
  nav_panel("Call on someone", value = "pick",
    layout_sidebar(
      sidebar = sidebar(width = 340,
        selectInput("pick_filter", "Choose from students who\u2026", choices = NULL),
        conditionalPanel("input.pick_filter && input.pick_filter.indexOf('started_by:') === 0",
          sliderInput("pick_week", "By week", 1, 26, 6, step = 1)),
        uiOutput("pick_matches"),
        actionButton("pick", "Pick a student", class = "btn-primary w-100", icon = icon("shuffle")),
        uiOutput("called_box")
      ),
      card(full_screen = TRUE, card_body(uiOutput("picked"), plotOutput("picked_plot", height = "430px")))
    )
  ),
  nav_panel("Chance", value = "chance",
    uiOutput("ex_status"),
    navset_card_tab(
      nav_panel("Exemplar epidemics",
        radioButtons("fan_what", NULL, inline = TRUE, c("Reported cases" = "reported_cases", "Deaths" = "deaths")),
        plotOutput("fans", height = "680px")),
      nav_panel("Outcomes",
        radioButtons("exout_metric", NULL, inline = TRUE, c("Deaths" = "deaths", "Cost" = "cost")),
        plotOutput("exout", height = "560px")),
      nav_panel("Summary", tableOutput("ex_table"))
    )
  ),
  nav_panel("Replay", value = "replay",
    layout_sidebar(
      sidebar = sidebar(width = 340,
        selectInput("replay_game", "Game", choices = NULL),
        numericInput("replay_n", "Replays", 500, min = 50, max = 2000, step = 50),
        actionButton("replay_run", "How much was luck?", class = "btn-primary w-100", icon = icon("dice")),
        p(class = "text-muted small mt-2",
          "Replays the student\u2019s exact choices with different random luck, to separate the decisions from chance.")),
      card(card_body(uiOutput("replay_info"), plotOutput("replay_plot", height = "400px"))),
      card(card_body(plotOutput("luck", height = "430px")))
    )
  ),
  nav_panel("Sessions", value = "sessions",
    card(card_header("Class sessions on this laptop"),
      DT::DTOutput("sessions"),
      div(class = "d-flex flex-wrap gap-2 mt-2",
        actionButton("sess_view", "View", class = "btn-primary btn-sm"),
        actionButton("sess_reopen", "Reopen", class = "btn-outline-secondary btn-sm"),
        actionButton("sess_close", "Close", class = "btn-outline-secondary btn-sm"),
        actionButton("sess_delete", "Delete data\u2026", class = "btn-outline-danger btn-sm"))),
    card(card_header("Rehearse without a class"),
      p("Adds a local session (never sent to the relay) with simulated students, so you can try every view."),
      div(class = "d-flex gap-2 align-items-end",
        numericInput("demo_n", "Students", 30, min = 3, max = 150, width = "120px"),
        actionButton("demo", "Create a demo class", class = "btn-outline-primary")))
  ),
  nav_spacer(),
  nav_item(uiOutput("nav_status", class = "uflu-status text-light"))
)

# ---- server ----------------------------------------------------------------

server <- function(input, output, session) {
  rv <- reactiveValues(code = NULL, relay_error = NULL, last_sync = NULL, selected = NULL,
                       called = character(), picked = NULL, click_point = NULL,
                       timeline_ids = integer(), luck = list(), sess_bump = 0)
  ex_jobs <- reactiveVal(list())    # exemplar runs, keyed by scenario hash
  replays <- new.env()              # replayed games, keyed by submission id

  # Resume a class that is still open (e.g. after the app was restarted)
  open_s <- db_open_session()
  if (!is.null(open_s)) {
    rv$code <- open_s$code
    showNotification(sprintf("Resumed class %s, which is still open.", open_s$code), duration = 8)
  }

  sessions_all <- reactive({ rv$sess_bump; fp(); db_sessions() })
  cur <- reactive({
    s <- sessions_all(); code <- rv$code
    if (is.null(code) || !code %in% s$code) return(NULL)
    as.list(s[s$code == code, ])
  })
  is_open <- reactive({ s <- cur(); !is.null(s) && is.na(s$closed_at) && is_relay_code(s$code) })
  scen <- reactive({
    s <- cur(); req(s)
    BY_HASH[[s$scenario_hash %||% ""]] %||% SCENARIOS[[s$scenario]] %||% SCENARIOS[[1]]
  })

  # Local data for the current session, re-read whenever it changes
  fp <- reactivePoll(1000, session,
    checkFunc = function() { code <- isolate(rv$code); paste(code, db_fingerprint(code)) },
    valueFunc = function() now_utc())
  cg <- reactive({
    fp(); s <- cur(); req(s)
    class_games(db_submissions(s$code), scen())
  })
  games_all <- reactive(cg()$games)
  games <- reactive(select_games(games_all(), input$which_games %||% "all"))
  H <- reactive(scen()$time$horizon_intervals)

  # ---- relay polling ----
  observe({
    req(is_open())
    s <- isolate(cur())
    invalidateLater(POLL_MS)
    res <- tryCatch(relay_sync(list(code = s$code, scenario_hash = s$scenario_hash), BY_HASH),
                    error = function(e) e)
    if (inherits(res, "error")) {
      rv$relay_error <- conditionMessage(res)
    } else {
      rv$relay_error <- NULL; rv$last_sync <- Sys.time()
      if (res$rejected > 0) showNotification(sprintf("%d result(s) rejected as malformed.", res$rejected), type = "warning")
    }
  })

  # ---- sessions ----
  start_session <- function(sc) {
    if (!relay_configured()) {
      showNotification("Set UFLU_RELAY_URL and UFLU_RELAY_TOKEN in master/.Renviron, then restart the app.",
                       type = "error", duration = NULL)
      return(invisible(FALSE))
    }
    used <- db_sessions()$code
    repeat { code <- new_session_code(); if (!code %in% used) break }
    ok <- tryCatch({ relay_open(code, sc$id); TRUE }, error = function(e) {
      showNotification(paste("Couldn't open the class on the relay:", conditionMessage(e)), type = "error", duration = NULL)
      FALSE })
    if (!ok) return(invisible(FALSE))
    db_add_session(code, sc$id, sc$hash)
    rv$code <- code; rv$selected <- NULL; rv$called <- character(); rv$picked <- NULL
    rv$sess_bump <- rv$sess_bump + 1
    invisible(TRUE)
  }

  observeEvent(input$new_session, {
    s <- cur()
    if (isTRUE(is_open()) && nrow(db_submissions(s$code)) > 0) {
      showModal(modalDialog(title = "Start a new class?",
        sprintf("Class %s is still open. It will stay open (you can close it from Sessions) and its results are kept.", s$code),
        footer = tagList(modalButton("Cancel"), actionButton("new_confirm", "Start a new class", class = "btn-primary"))))
    } else start_session(SCENARIOS[[input$scenario]])
  })
  observeEvent(input$new_confirm, { removeModal(); start_session(SCENARIOS[[input$scenario]]) })

  close_session <- function(code) {
    s <- sessions_all(); s <- s[s$code == code, ]
    if (is_relay_code(code) && relay_configured()) {
      try(relay_sync(list(code = code, scenario_hash = s$scenario_hash), BY_HASH), silent = TRUE)
      err <- tryCatch({ relay_close(code); NULL }, error = function(e) conditionMessage(e))
      if (!is.null(err)) showNotification(paste("Relay:", err), type = "warning")
    }
    db_set_closed(code)
    rv$sess_bump <- rv$sess_bump + 1
    showNotification(sprintf("Class %s closed: no more results will be accepted.", code))
  }
  reopen_session <- function(code) {
    if (!is_relay_code(code)) return(showNotification("Demo classes can't be opened to students.", type = "warning"))
    s <- sessions_all(); s <- s[s$code == code, ]
    ok <- tryCatch({ relay_open(code, s$scenario); TRUE }, error = function(e) {
      showNotification(paste("Relay:", conditionMessage(e)), type = "error"); FALSE })
    if (ok) { db_set_closed(code, FALSE); rv$code <- code; rv$sess_bump <- rv$sess_bump + 1 }
  }
  observeEvent(input$close_cur, { req(cur()); close_session(cur()$code) })
  observeEvent(input$reopen_cur, { req(cur()); reopen_session(cur()$code) })

  output$session_box <- renderUI({
    s <- cur()
    if (is.null(s)) return(p(class = "text-muted mt-3", "No class selected."))
    link <- client_link(CLIENT_URL, s$code)
    status <- if (!is_relay_code(s$code)) span(class = "text-muted", "demo (local only)")
      else if (!is.na(s$closed_at)) span(class = "text-muted", "closed")
      else if (!is.null(rv$relay_error)) span(class = "text-danger", "relay error: ", rv$relay_error)
      else span(class = "text-success", "open \u00b7 relay connected \u2713")
    tagList(
      div(class = "mt-3", strong("Class "), code(s$code), br(), status),
      if (is_relay_code(s$code)) tagList(
        tags$button(class = "btn btn-outline-secondary btn-sm mt-2", type = "button",
          onclick = sprintf("navigator.clipboard.writeText('%s'); this.innerText='Link copied \u2713'", link),
          icon("link"), "Copy student link"),
        p(tags$small(class = "text-muted text-break", link))),
      if (isTRUE(is_open())) actionButton("close_cur", "Close class", class = "btn-outline-danger btn-sm", icon = icon("lock"))
      else if (is_relay_code(s$code)) actionButton("reopen_cur", "Reopen class", class = "btn-outline-secondary btn-sm")
    )
  })

  # ---- join screen ----
  output$join_screen <- renderUI({
    s <- cur()
    if (is.null(s)) {
      return(div(class = "p-4", h3("Start a class"),
        p("Choose a scenario and press ", strong("Start a new class"), ". Students join by scanning the QR code,",
          "typing the class code, or opening the link (copy it into Moodle, Teams or an email).")))
    }
    sc <- scen()
    host <- sub("/$", "", sub("^https?://", "", CLIENT_URL))
    div(class = "uflu-join",
      div(class = "d-flex align-items-center gap-3 mb-2",
        tags$img(src = file.path("scen", basename(sc$dir), sc$logo), alt = "", style = "height:4.5rem"),
        h2(class = "m-0", sc$title)),
      layout_columns(col_widths = breakpoints(sm = 12, lg = c(5, 7)),
        div(plotOutput("qr", height = "40vh"),
            p(class = "text-center muted", "Scan with your phone camera")),
        div(
          p(class = "mb-0", "Or go to ", strong(host), " and enter"),
          div(class = "uflu-code", s$code),
          p(class = "muted", "or open the link your instructor posted"),
          div(class = "uflu-counts mt-4", uiOutput("join_counts", inline = TRUE)),
          if (!is.na(s$closed_at) && is_relay_code(s$code)) p(class = "text-danger", "This class is closed.")
        )
      )
    )
  })
  output$qr <- renderPlot({
    s <- cur(); req(s, is_relay_code(s$code))
    op <- par(mar = c(0, 0, 0, 0)); on.exit(par(op))
    plot(qrcode::qr_code(paste0(client_link(CLIENT_URL, s$code), "&via=qr"), ecl = "M"))
  }, res = 96)
  output$join_counts <- renderUI({
    s <- cur(); req(s)
    tagList(sprintf("%d joined \u00b7 %d results", s$joined, s$results),
      if (s$rejected > 0) span(class = "uflu-flag ms-2 fs-6", sprintf("(%d rejected)", s$rejected)))
  })

  output$nav_status <- renderUI({
    s <- cur()
    if (is.null(s)) return("No class")
    dot <- if (!isTRUE(is_open())) "" else if (is.null(rv$relay_error)) "\u25cf " else "\u25b2 "
    col <- if (!isTRUE(is_open())) "" else if (is.null(rv$relay_error)) "color:#7fd69b" else "color:#ffb36b"
    span(span(style = col, dot), sprintf("Class %s \u00b7 %d joined \u00b7 %d results", s$code, s$joined, s$results))
  })

  # ---- pasted results codes ----
  observeEvent(input$add_code, {
    s <- cur()
    if (is.null(s)) return(showNotification("Start or select a class first.", type = "warning"))
    txt <- tryCatch(decode_results_code(input$paste_code), error = function(e) e)
    if (inherits(txt, "error")) return(showNotification(conditionMessage(txt), type = "error"))
    chk <- check_payloads(data.frame(relay_id = NA_integer_, received_at = now_utc(), payload = txt),
                          list(code = s$code, scenario_hash = s$scenario_hash), BY_HASH, source = "code")
    if (nrow(chk$rejected)) return(showNotification(paste("Not added:", chk$rejected$reason), type = "error"))
    n <- db_insert_results(s$code, chk$ok)
    if (n == 0) showNotification("Already have that game.", type = "message")
    else {
      fl <- flag_text(chk$ok$flags)
      showNotification(paste0("Added ", chk$ok$nickname, "\u2019s game.", if (length(fl)) paste0(" Note: ", paste(fl, collapse = "; "), ".")),
                       type = if (length(fl)) "warning" else "message", duration = 8)
      updateTextAreaInput(session, "paste_code", value = "")
    }
  })

  # ---- exemplars (background) ----
  observe({
    sc <- scen()
    jobs <- isolate(ex_jobs())
    if (is.null(jobs[[sc$hash]])) { jobs[[sc$hash]] <- exemplar_start(sc); ex_jobs(jobs) }
  })
  observe({
    jobs <- ex_jobs()
    running <- names(Filter(function(j) identical(j$state, "running"), jobs))
    if (!length(running)) return()
    invalidateLater(1000)
    for (h in running) jobs[[h]] <- exemplar_poll(jobs[[h]])
    if (!identical(vapply(jobs, `[[`, "", "state"), vapply(isolate(ex_jobs()), `[[`, "", "state"))) ex_jobs(jobs)
  })
  ex_job <- reactive(ex_jobs()[[scen()$hash]])
  ex <- reactive({ j <- ex_job(); if (identical(j$state, "done")) j$value })

  output$ex_status <- renderUI({
    j <- ex_job(); req(j)
    switch(j$state,
      running = div(class = "alert alert-info", icon("spinner", class = "fa-spin"),
                    " Replaying the exemplar strategies many times in the background\u2026 (about 15 s the first time; cached afterwards)"),
      failed = div(class = "alert alert-danger", "Exemplar runs failed: ", j$error),
      none = div(class = "alert alert-secondary", "This scenario has no exemplars.yaml."),
      done = p(class = "text-muted", sprintf("Each exemplar strategy replayed %d times (seeds 1\u2013%d).", j$value$n, j$value$n)))
  })

  # ---- selection shared by all views ----
  sel_game <- reactive({
    g <- games_all(); id <- rv$selected
    if (is.null(id) || is.null(g) || !id %in% g$id) return(NULL)
    g[g$id == id, ]
  })
  replay_of <- function(id) {
    key <- as.character(id)
    if (!is.null(replays[[key]])) return(replays[[key]])
    p <- cg()$payloads[[key]]
    sc <- BY_HASH[[p$scenario_hash]]
    out <- if (is.null(sc)) list(verified = FALSE, reason = "scenario file not available", game = NULL)
           else tryCatch(game_replay(sc, p), error = function(e) list(verified = FALSE, reason = conditionMessage(e), game = NULL))
    replays[[key]] <- out
    out
  }
  output$selected_banner <- renderUI({
    g <- sel_game(); if (is.null(g)) return(NULL)
    div(class = "uflu-selected mb-2 d-flex flex-wrap gap-3 align-items-center",
      strong(g$nickname, if (g$play > 1) paste0("(game ", g$play, ")")), span(game_blurb(g)),
      actionLink("sel_replay", "Replay this game"), actionLink("sel_clear", "Clear"))
  })
  observeEvent(input$sel_clear, rv$selected <- NULL)
  observeEvent(input$sel_replay, {
    updateSelectInput(session, "replay_game", selected = rv$selected)
    nav_select("nav", "replay")
  })

  # ---- class views ----
  output$class_counts <- renderUI({
    g <- games(); a <- games_all()
    if (is.null(a)) return(span(class = "text-muted", "No results yet"))
    fl <- sum(nzchar(a$flags))
    span(sprintf("%d games from %d students", nrow(g), length(unique(g$nickname))),
         if (fl) span(class = "uflu-flag ms-2", sprintf("\u26a0 %d flagged (see Table)", fl)))
  })
  output$scatter <- renderPlot({
    plot_scatter(games(), if (isTRUE(input$show_ex)) ex(), selected_id = rv$selected)
  }, res = 96)
  observeEvent(input$scatter_click, {
    cl <- input$scatter_click; g <- games(); req(cl, g, nrow(g))
    rv$click_point <- list(deaths = inv_x(cl$x), cost = inv_y(cl$y))
    d <- sqrt((scatter_x(g$deaths) - cl$x)^2 + (scatter_y(g$cost) - cl$y)^2)
    rv$selected <- if (min(d) < 0.12) g$id[which.min(d)] else NULL
  })
  output$curves <- renderPlot(plot_curves(cg(), games(), H(), input$curve_what, rv$selected), res = 96)
  output$timeline <- renderPlot({
    rv$timeline_ids <- plot_timeline(cg(), games(), H(), rv$selected)
  }, res = 96, height = function() {
    n <- NROW(isolate(games())); min(1600, max(320, 90 + 20 * n))
  })
  observeEvent(input$timeline_click, {
    i <- round(input$timeline_click$y); ids <- rv$timeline_ids
    if (i >= 1 && i <= length(ids)) rv$selected <- ids[i]
  })
  output$dists <- renderPlot(plot_distributions(games(), rv$selected), res = 96)
  output$table <- DT::renderDT({
    g <- games()
    if (is.null(g) || !nrow(g)) return(DT::datatable(data.frame(` ` = "No results yet", check.names = FALSE),
                                                     rownames = FALSE, options = list(dom = "t")))
    DT::datatable(class_table(cg(), g), rownames = FALSE, selection = "single",
                  options = list(ordering = FALSE, pageLength = 100, dom = "ft", language = list(search = "Find:")))
  })
  observeEvent(input$table_rows_selected, {
    g <- games(); i <- input$table_rows_selected
    if (length(i)) rv$selected <- g$id[i]
  })
  output$csv <- downloadHandler(
    filename = function() sprintf("uflu-%s-%s.csv", cur()$code, format(Sys.Date())),
    content = function(file) utils::write.csv(class_table(cg(), games_all(), for_csv = TRUE), file, row.names = FALSE))

  # ---- call on a student ----
  observe({
    ch <- picker_choices(cg())
    sel <- isolate(input$pick_filter)
    if (is.null(sel) || !nzchar(sel) || !sel %in% unlist(ch)) sel <- "any"
    updateSelectInput(session, "pick_filter", choices = ch, selected = sel)
    updateSliderInput(session, "pick_week", max = H())
  })
  pick_mask <- reactive({
    g <- games(); req(g, input$pick_filter)
    filter_games(g, input$pick_filter, input$pick_week, rv$click_point)
  })
  output$pick_matches <- renderUI({
    if (identical(input$pick_filter, "near") && is.null(rv$click_point)) {
      return(p(class = "text-muted small", "First click a point on Class \u203a Deaths vs cost."))
    }
    g <- games(); m <- pick_mask()
    n <- length(unique(g$nickname[m])); left <- length(setdiff(unique(g$nickname[m]), rv$called))
    p(class = "small", sprintf("%d student%s match, %d not yet called.", n, if (n == 1) "" else "s", left))
  })
  observeEvent(input$pick, {
    g <- games(); req(g)
    res <- pick_student(g, pick_mask(), rv$called)
    if (is.null(res$game)) { rv$picked <- list(none = TRUE); return() }
    rv$picked <- res
    rv$called <- union(rv$called, res$game$nickname)
    rv$selected <- res$game$id
  })
  output$picked <- renderUI({
    r <- rv$picked
    if (is.null(r)) return(p(class = "text-muted", "Choose who to pick from, then press Pick a student."))
    if (isTRUE(r$none)) return(p(class = "text-muted", "No students match that choice."))
    g <- r$game
    tagList(div(class = "uflu-big-name", g$nickname),
      p(class = "fs-5", game_blurb(g)),
      if (!r$fresh) p(class = "text-muted small", "Everyone who matches has been called already, so this is a repeat."))
  })
  output$picked_plot <- renderPlot({
    r <- rv$picked; req(r, !isTRUE(r$none))
    rp <- replay_of(r$game$id)
    if (is.null(rp$game)) return(empty_plot(paste("Can't show this game:", rp$reason)))
    plot_game(rp$game, final = TRUE)
  }, res = 96)
  output$called_box <- renderUI({
    if (!length(rv$called)) return(NULL)
    tagList(hr(), p(class = "small mb-1", strong("Called so far: "), paste(rv$called, collapse = ", ")),
            actionLink("called_reset", "Start again"))
  })
  observeEvent(input$called_reset, rv$called <- character())

  # ---- chance ----
  output$fans <- renderPlot({
    e <- ex(); validate(need(e, "Waiting for the exemplar runs\u2026"))
    plot_fans(e, cg(), games(), H(), input$fan_what)
  }, res = 96)
  output$exout <- renderPlot({
    e <- ex(); validate(need(e, "Waiting for the exemplar runs\u2026"))
    plot_ex_outcomes(e, games(), input$exout_metric)
  }, res = 96)
  output$ex_table <- renderTable({
    e <- ex(); validate(need(e, "Waiting for the exemplar runs\u2026"))
    row <- function(lab, d, k, f) data.frame(Strategy = lab, `Median deaths` = fmt_n(stats::median(d)),
      `Deaths (90% range)` = paste(fmt_n(stats::quantile(d, .05)), "\u2013", fmt_n(stats::quantile(d, .95))),
      `Median cost` = gbp(stats::median(k)), `Died out early` = sprintf("%d%%", round(100 * mean(f))), check.names = FALSE)
    out <- do.call(rbind, lapply(names(e$res), function(id) {
      s <- e$res[[id]]$summary; row(e$labels[[id]], s$deaths, s$cost_total, s$faded_out) }))
    g <- games()
    if (!is.null(g) && nrow(g)) out <- rbind(row(sprintf("This class (%d games)", nrow(g)), g$deaths, g$cost, g$faded_out), out)
    out
  }, striped = TRUE, width = "100%")

  # ---- replay ----
  observe({
    g <- games_all()
    ch <- if (is.null(g)) character() else
      stats::setNames(g$id, sprintf("%s%s \u2014 %s deaths, %s", g$nickname, ifelse(g$play > 1, paste0(" (game ", g$play, ")"), ""),
                                    fmt_n(g$deaths), gbp(g$cost)))
    sel <- isolate(input$replay_game)
    updateSelectInput(session, "replay_game", choices = ch, selected = if (!is.null(sel) && sel %in% ch) sel else rv$selected)
  })
  # The replay tab follows whichever game was last selected anywhere
  observeEvent(rv$selected, updateSelectInput(session, "replay_game", selected = rv$selected), ignoreNULL = TRUE)
  replay_row <- reactive({ g <- games_all(); req(g, input$replay_game); g[g$id == as.integer(input$replay_game), ] })
  output$replay_info <- renderUI({
    g <- replay_row(); req(nrow(g))
    rp <- replay_of(g$id)
    tagList(h4(g$nickname, if (g$play > 1) paste0("(game ", g$play, ")")), p(game_blurb(g)),
      if (isTRUE(rp$verified)) p(class = "text-success", "\u2713 Verified: replaying the seed and choices reproduces these results exactly.")
      else p(class = "uflu-flag", "\u26a0 Not verified: ", rp$reason %||% "replay differs"),
      if (nzchar(g$flags)) p(class = "uflu-flag small", paste(flag_text(g$flags), collapse = "; ")))
  })
  output$replay_plot <- renderPlot({
    g <- replay_row(); req(nrow(g))
    rp <- replay_of(g$id)
    if (is.null(rp$game)) return(empty_plot("Can't replay this game here."))
    plot_game(rp$game, final = TRUE)
  }, res = 96)
  observeEvent(input$replay_run, {
    g <- replay_row(); req(nrow(g))
    p <- cg()$payloads[[as.character(g$id)]]
    sc <- BY_HASH[[p$scenario_hash]]
    if (is.null(sc)) return(showNotification("That game was played on a scenario file this app doesn't have.", type = "error"))
    n <- max(50, min(2000, input$replay_n %||% 500))
    res <- withProgress(message = sprintf("Replaying %d times\u2026", n), value = 0.3,
                        run_replicates(sc, p$choices, n = n, seed = 1L))
    rv$luck[[as.character(g$id)]] <- res
  })
  output$luck <- renderPlot({
    g <- replay_row(); req(nrow(g))
    r <- rv$luck[[as.character(g$id)]]
    if (is.null(r)) return(empty_plot("Press \u201cHow much was luck?\u201d to replay these choices many times."))
    plot_luck(r, g)
  }, res = 96)

  # ---- sessions tab ----
  output$sessions <- DT::renderDT({
    s <- sessions_all()
    sc_title <- vapply(s$scenario, function(id) SCENARIOS[[id]]$title %||% id, "")
    d <- data.frame(Class = s$code, Scenario = sc_title,
                    Started = format(as.POSIXct(s$created_at, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"), "%d %b %Y %H:%M", tz = ""),
                    Status = ifelse(!grepl(CODE_REGEX, s$code), "demo", ifelse(is.na(s$closed_at), "open", "closed")),
                    Joined = s$joined, Results = s$results, Rejected = s$rejected, check.names = FALSE)
    DT::datatable(d, rownames = FALSE, selection = list(mode = "single", selected = match(isolate(rv$code), s$code)),
                  options = list(ordering = FALSE, dom = "tp", pageLength = 15))
  })
  sess_pick <- reactive({
    i <- input$sessions_rows_selected; s <- sessions_all()
    if (!length(i)) { showNotification("Select a session in the table first.", type = "warning"); return(NULL) }
    s$code[i]
  })
  observeEvent(input$sess_view, { code <- sess_pick(); req(code)
    rv$code <- code; rv$selected <- NULL; rv$called <- character(); rv$picked <- NULL
    nav_select("nav", "class") })
  observeEvent(input$sess_reopen, { code <- sess_pick(); req(code); reopen_session(code) })
  observeEvent(input$sess_close, { code <- sess_pick(); req(code); close_session(code) })
  observeEvent(input$sess_delete, { code <- sess_pick(); req(code)
    showModal(modalDialog(title = paste("Delete class", code, "?"),
      "This deletes its results from this laptop and from the relay. It can't be undone.",
      footer = tagList(modalButton("Cancel"), actionButton("sess_delete_ok", "Delete", class = "btn-danger"))))
  })
  observeEvent(input$sess_delete_ok, {
    code <- sessions_all()$code[input$sessions_rows_selected]; req(code)
    removeModal()
    if (is_relay_code(code) && relay_configured()) {
      err <- tryCatch({ relay_purge(code); NULL }, error = function(e) conditionMessage(e))
      if (!is.null(err)) return(showNotification(paste("Relay: ", err, "\u2014 nothing deleted."), type = "error"))
    }
    db_delete_session(code)
    if (identical(rv$code, code)) rv$code <- NULL
    rv$sess_bump <- rv$sess_bump + 1
    showNotification(sprintf("Class %s deleted.", code))
  })
  observeEvent(input$demo, {
    sc <- SCENARIOS[[input$scenario]]
    n <- max(3, min(150, input$demo_n %||% 30))
    code <- paste0("DEMO", sprintf("%02d", sum(grepl("^DEMO", db_sessions()$code)) + 1))
    withProgress(message = sprintf("Simulating %d students\u2026", n), value = 0.5, {
      pl <- demo_payloads(sc, code, n, seed = sample.int(1e6, 1))
      db_add_session(code, sc$id, sc$hash)
      chk <- check_payloads(data.frame(relay_id = NA_integer_, received_at = now_utc(), payload = pl),
                            list(code = code, scenario_hash = sc$hash), BY_HASH, source = "demo")
      db_insert_results(code, chk$ok)
      db_set_closed(code)
    })
    rv$code <- code; rv$selected <- NULL; rv$called <- character(); rv$picked <- NULL
    rv$sess_bump <- rv$sess_bump + 1
    nav_select("nav", "class")
  })
}

shinyApp(ui, server)
