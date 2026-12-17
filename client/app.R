# SPDX-License-Identifier: GPL-3.0-or-later
# UFlu student app (Shinylive: runs entirely in the student's browser).
# Screens: start (scenario and nickname) -> intro -> game -> end.
# The loading screen in index.html (client/loader/) handles joining a class
# while webR starts; tools/build_client.R assembles everything.
library(shiny)
suppressPackageStartupMessages(library(bslib))
library(uflusim)

RELAY_URL <- "https://uflu-relay.RELAY_SUBDOMAIN.workers.dev"  # set by tools/build_client.R
CLIENT_VERSION <- "dev"                                          # set by tools/build_client.R
if (grepl("RELAY_SUBDOMAIN", RELAY_URL) && nzchar(Sys.getenv("UFLU_RELAY_URL"))) {
  RELAY_URL <- sub("/$", "", Sys.getenv("UFLU_RELAY_URL"))   # development: shiny::runApp("client")
}

for (f in list.files("R", pattern = "[.]R$", full.names = TRUE)) source(f, local = TRUE)

# ---- scenarios and word lists (copied in by the build; repo paths in development)
if (dir.exists("www/scenarios")) {
  SCEN_ROOT <- "www/scenarios"
} else {
  SCEN_ROOT <- "../scenarios"
  addResourcePath("scenarios", normalizePath(SCEN_ROOT))
}
SCENARIOS <- list()
for (d in list.dirs(SCEN_ROOT, recursive = FALSE)) {
  if (!file.exists(file.path(d, "scenario.yaml"))) next
  sc <- tryCatch(read_scenario(d), error = function(e) { message(conditionMessage(e)); NULL })
  if (!is.null(sc)) SCENARIOS[[sc$id]] <- sc
}
WORDS <- jsonlite::fromJSON(if (file.exists("www/nicknames.json")) "www/nicknames.json" else "../shared/nicknames.json")

img_url <- function(sc, path) file.path("scenarios", basename(sc$dir), path)
random_nickname <- function() paste(sample(WORDS$adjectives, 1), sample(WORDS$animals, 1))
valid_nickname <- function(x) {
  m <- regmatches(x, regexec("^([A-Z][a-z]+) ([A-Z][a-z]+)( [0-9]+)?$", x))[[1]]
  length(m) == 4 && m[2] %in% WORDS$adjectives && m[3] %in% WORDS$animals
}
seeds_of <- function(sc) {                  # people already infected at the start
  tot <- seir2_totals(sc$params, sc$init)
  sum(tot[c("E", "I"), ])
}
nick_base <- function(x) sub(" [0-9]+$", "", x)
md <- function(text) HTML(as.character(markdown(text)))
fallback_code <- function(body) {
  paste0("UFLU1.", jsonlite::base64_enc(memCompress(charToRaw(enc2utf8(body)), "gzip")))
}

# ---- UI ---------------------------------------------------------------------------

ui <- page_fillable(
  fillable = FALSE, padding = c(10, 12),
  title = "UFlu",
  theme = bs_theme(version = 5, primary = "#0072B2", success = "#00795a", danger = "#b23c00",
                   "font-size-base" = "1rem"),
  tags$head(
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
    tags$link(rel = "stylesheet", href = "uflu.css"),
    tags$link(rel = "icon", href = "favicon.png"),
    tags$script(src = "uflu.js")
  ),
  navset_hidden(
    id = "screen",
    nav_panel_hidden("start", uiOutput("start_ui")),
    nav_panel_hidden("intro", uiOutput("intro_ui")),
    nav_panel_hidden("game", uiOutput("game_ui")),
    nav_panel_hidden("end", uiOutput("end_ui"))
  )
)

# ---- server ---------------------------------------------------------------------

server <- function(input, output, session) {
  rv <- reactiveValues(join = NULL, nickname = "", nick_pending = FALSE, scenario = NULL,
                       game = NULL, plays = 0L, submit = NULL, news = character())

  go <- function(screen) {
    nav_select("screen", screen)
    session$sendCustomMessage("uflu_scroll_top", list())
  }
  class_mode <- reactive(!is.null(rv$join) && identical(rv$join$mode, "class"))

  # ---- join and nickname --------------------------------------------------------------
  observeEvent(input$join, {
    j <- input$join
    rv$join <- j
    if (identical(j$mode, "class")) {
      want <- if (valid_nickname(j$nickname %||% "")) nick_base(j$nickname) else random_nickname()
      register_nickname(want)
      if (nzchar(j$scenario %||% "") && !is.null(SCENARIOS[[j$scenario]])) rv$scenario <- SCENARIOS[[j$scenario]]
    }
  })
  register_nickname <- function(want) {
    rv$nickname <- want
    rv$nick_pending <- TRUE
    session$sendCustomMessage("uflu_hello", list(relay = RELAY_URL, session = rv$join$session, nickname = want))
  }
  observeEvent(input$hello_result, {
    r <- input$hello_result
    if (!identical(r$asked, nick_base(rv$nickname))) return()
    rv$nick_pending <- FALSE
    if (isTRUE(r$ok) && valid_nickname(r$nickname %||% "")) rv$nickname <- r$nickname
  })
  observeEvent(input$reroll, {
    req(class_mode(), rv$plays == 0)
    repeat { n <- random_nickname(); if (n != nick_base(rv$nickname)) break }
    register_nickname(n)
  })

  # ---- start screen -----------------------------------------------------------------
  output$start_ui <- renderUI({
    j <- rv$join
    if (is.null(j)) return(div(class = "uflu-center", p("Starting\u2026")))
    class_sc <- if (identical(j$mode, "class")) j$scenario else ""
    offered <- if (nzchar(class_sc %||% "") && !is.null(SCENARIOS[[class_sc]])) SCENARIOS[class_sc] else SCENARIOS
    tagList(
      div(class = "uflu-start-head",
        h1("UFlu"),
        if (identical(j$mode, "class")) {
          div(class = "uflu-badge-row",
            span(class = "badge text-bg-primary uflu-badge", paste("Class", j$session)),
            div(class = "uflu-nick",
              span("Your nickname: "),
              strong(class = "uflu-nickname", if (rv$nick_pending) paste0(rv$nickname, "\u2026") else rv$nickname),
              if (rv$plays == 0) actionButton("reroll", "New name", class = "btn-sm btn-outline-secondary ms-2")
            ),
            p(class = "uflu-small",
              "Your instructor may call on you by this name. It's chosen at random, so nobody else knows who you are.",
              if (rv$plays > 0) " It stays the same for the rest of the class.")
          )
        } else {
          span(class = "badge text-bg-secondary uflu-badge", "Practice mode: results aren't sent")
        }
      ),
      if (nzchar(class_sc %||% "") && is.null(SCENARIOS[[class_sc]])) {
        div(class = "alert alert-warning",
            sprintf("Your class is using the scenario '%s', which this version of the app doesn't have. Try reloading the page.", class_sc))
      },
      h2(class = "h5 mt-3", if (length(offered) == 1) "Your scenario" else "Choose a scenario"),
      div(class = "uflu-scen-list",
        lapply(names(offered), function(id) {
          sc <- offered[[id]]
          card(class = "uflu-scen-card",
            tags$img(src = img_url(sc, sc$logo), alt = "", class = "uflu-scen-logo"),
            div(h3(class = "h5", sc$title),
                actionButton(paste0("pick_", match(id, names(SCENARIOS))), "Play", class = "btn-primary btn-lg"))
          )
        })
      ),
      p(class = "uflu-credits", SCENARIOS[[1]]$credits$images %||% "", br(),
        "UFlu is free software (GNU GPL v3 or later). ", tags$a(href = "https://github.com/MonkeyMyshkin/UFlu", target = "_blank", "Source code"))
    )
  })
  lapply(seq_along(SCENARIOS), function(i) {
    observeEvent(input[[paste0("pick_", i)]], {
      rv$scenario <- SCENARIOS[[i]]
      go("intro")
    }, ignoreInit = TRUE)
  })

  # ---- intro --------------------------------------------------------------------------
  output$intro_ui <- renderUI({
    sc <- rv$scenario; req(sc)
    H <- sc$time$horizon_intervals
    sv <- sc$surveillance
    lag <- switch(sv$case_definition,
      recovery = "Cases are counted when people recover, so the figures you see lag about a week behind the real outbreak.",
      onset = "Cases are counted when symptoms start, a couple of days after infection.",
      infection = "Cases are counted as soon as people are infected.")
    extra <- c(
      if (sv$reporting_fraction < 1) sprintf("Only about %d%% of cases are ever reported.", round(100 * sv$reporting_fraction)),
      if (sv$reporting_delay_intervals > 0) sprintf("Reports arrive %d week%s late.", sv$reporting_delay_intervals,
                                                    if (sv$reporting_delay_intervals > 1) "s" else "")
    )
    div(class = "uflu-narrow",
      tags$img(src = img_url(sc, sc$intro$image), alt = sc$intro$alt, class = "uflu-hero"),
      h1(class = "h3 mt-3", sc$title),
      md(template_fill(sc$intro$text, list(horizon = H))),
      card(class = "uflu-howto",
        card_header("How to play"),
        tags$ul(
          tags$li(HTML("Each turn is one week. Switch measures on or off, then press <strong>Advance one week</strong> (or Enter).")),
          tags$li("Measures cost money every day they're in force. So does every case and every death."),
          tags$li(paste(c(lag, extra), collapse = " ")),
          tags$li(sprintf("The game lasts up to %d weeks, and ends early if the outbreak dies out.", H)),
          tags$li(if (class_mode()) HTML(sprintf("When you finish, your results go to your instructor under your nickname, <strong>%s</strong>.",
                                                 htmltools::htmlEscape(rv$nickname)))
                  else "Practice mode: your results aren't sent to anyone.")
        )
      ),
      div(class = "d-flex gap-2 mt-3 mb-4",
        actionButton("start_game", "Start", class = "btn-primary btn-lg"),
        actionButton("back_start", "Back", class = "btn-outline-secondary btn-lg"))
    )
  })
  observeEvent(input$back_start, go("start"))
  observeEvent(input$start_game, new_game())

  new_game <- function() {
    sc <- rv$scenario; req(sc)
    g <- game_new(sc)
    rv$game <- g
    rv$submit <- NULL
    rv$news <- sprintf("Breaking: %s", sc$title)
    for (id in g$iv_ids) update_switch(paste0("iv_", id), value = FALSE)
    go("game")
    show_events(c(g$last$events_on, g$last$events_off))
  }

  # ---- game -------------------------------------------------------------------------------
  output$game_ui <- renderUI({
    sc <- rv$scenario; req(sc)
    days <- sc$time$reporting_interval_days
    layout_columns(
      col_widths = breakpoints(sm = 12, lg = c(8, 4)), gap = "0.75rem",
      div(
        uiOutput("status_bar"),
        card(class = "uflu-plot-card", plotOutput("plot", height = "390px")),
        div(class = "uflu-ticker", role = "status", `aria-live` = "polite", uiOutput("ticker", inline = TRUE))
      ),
      div(class = "uflu-policy",
        h2(class = "h5", uiOutput("policy_heading", inline = TRUE)),
        div(class = "uflu-iv-list",
          lapply(sc$interventions, function(iv) {
            card(class = "uflu-iv-card",
              tags$img(src = img_url(sc, iv$image), alt = iv$alt, class = "uflu-iv-img"),
              div(class = "uflu-iv-body",
                div(class = "d-flex align-items-start justify-content-between gap-2",
                  div(class = "uflu-iv-label", iv$label),
                  popover(
                    tags$button(type = "button", class = "btn btn-sm btn-outline-secondary uflu-info",
                                `aria-label` = paste("About:", iv$label), "i"),
                    iv$tooltip %||% "", br(), tags$small(sprintf("Cost: %s a day", format_gbp(iv$cost_per_day))),
                    title = iv$label, placement = "top")
                ),
                input_switch(paste0("iv_", iv$id), iv$label, value = FALSE)
              )
            )
          })
        ),
        div(class = "uflu-policy-cost", uiOutput("policy_cost", inline = TRUE)),
        actionButton("advance", HTML("Advance one week &#9654;"), class = "btn-primary btn-lg w-100 uflu-advance")
      )
    )
  })

  chosen <- reactive({
    sc <- rv$scenario; req(sc)
    vapply(sc$interventions, function(iv) isTRUE(input[[paste0("iv_", iv$id)]]), logical(1))
  })
  output$policy_heading <- renderText({
    g <- rv$game; req(g)
    if (g$finished) "Game over" else sprintf("Your measures for week %d", g$week + 1L)
  })
  output$policy_cost <- renderUI({
    sc <- rv$scenario; req(sc)
    per_day <- sum(vapply(sc$interventions, `[[`, 0, "cost_per_day")[chosen()])
    if (per_day == 0) span("No measures chosen: no cost this week.")
    else span("These measures cost ", strong(format_gbp(per_day * sc$time$reporting_interval_days)), " this week.")
  })
  output$status_bar <- renderUI({
    g <- rv$game; req(g)
    sc <- g$scenario
    shown <- unlist(sc$surveillance$shown)
    s <- game_summary(g)
    active_ev <- names(g$ev_active)[g$ev_active]
    ev_titles <- vapply(sc$events, function(e) e$on$title %||% e$id, "")[match(active_ev, g$ev_ids)]
    div(class = "uflu-status",
      span(class = "uflu-week", sprintf("Week %d of %d", min(g$week + 1L, g$horizon), g$horizon)),
      if ("deaths" %in% shown) span(sprintf("Deaths so far: %s", format(s$deaths[["total"]], big.mark = ","))),
      if ("costs" %in% shown) span(sprintf("Cost so far: %s", format_gbp(s$cost[["total"]]))),
      lapply(ev_titles, function(t) span(class = "badge text-bg-danger uflu-ev-badge", paste("\u26A0", t)))
    )
  })
  output$ticker <- renderUI({
    txt <- paste(rv$news, collapse = "   \u2022   ")
    span(class = "uflu-ticker-inner", txt)
  })
  output$plot <- renderPlot({
    g <- rv$game; req(g)
    plot_game(g)
  }, res = 96)

  observeEvent(input$advance, {
    g <- rv$game
    req(g, !g$finished)
    pol <- as.list(stats::setNames(chosen(), g$iv_ids))
    g <- game_advance(game_set_policy(g, pol))
    rv$game <- g
    rv$news <- if (length(g$last$news)) g$last$news else rv$news
    pops <- c(g$last$events_on, g$last$events_off)
    if (g$finished) finish_game(g)
    show_events(pops)
  })

  show_events <- function(pops) {
    if (!length(pops)) return(invisible())
    sc <- rv$scenario
    showModal(modalDialog(
      easyClose = TRUE, size = "m",
      title = if (length(pops) == 1) pops[[1]]$title else "News",
      lapply(pops, function(p) div(class = "uflu-event",
        if (!is.null(p$image)) tags$img(src = img_url(sc, p$image), alt = p$alt %||% "", class = "uflu-event-img"),
        if (length(pops) > 1) h3(class = "h5 mt-2", p$title),
        md(p$text))),
      footer = modalButton("Continue")
    ))
  }

  # ---- end of game and submission -------------------------------------------------------
  finish_game <- function(g) {
    rv$plays <- rv$plays + 1L
    if (class_mode()) submit_game(g)
    go("end")
  }
  submit_game <- function(g) {
    j <- rv$join
    p <- game_payload(g, session = j$session, nickname = rv$nickname, play_number = rv$plays)
    meta <- input$client_meta
    p$client_version <- CLIENT_VERSION
    p$submitted_at <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
    p$join_route <- j$route %||% ""
    p$load_ms <- meta$load_ms %||% NA
    p$device <- if (is.null(meta$width)) NA else if (meta$width < 768) "phone" else "laptop"
    body <- as.character(jsonlite::toJSON(p, auto_unbox = TRUE, digits = NA, null = "null", na = "null"))
    key <- paste(j$session, rv$plays, g$seed, sep = "-")
    rv$submit <- list(state = "sending", key = key, body = body, code = fallback_code(body), error = "")
    session$sendCustomMessage("uflu_post", list(url = paste0(RELAY_URL, "/s/", j$session, "/submit"),
                                                body = body, key = key))
  }
  observeEvent(input$post_result, {
    r <- input$post_result
    s <- rv$submit
    if (is.null(s) || !identical(r$key, s$key)) return()
    s$state <- if (isTRUE(r$ok)) "sent" else "failed"
    s$error <- r$error %||% ""
    rv$submit <- s
  })
  observeEvent(input$retry_send, {
    s <- rv$submit; req(s)
    s$state <- "sending"; rv$submit <- s
    session$sendCustomMessage("uflu_post", list(url = paste0(RELAY_URL, "/s/", rv$join$session, "/submit"),
                                                body = s$body, key = s$key))
  })
  observeEvent(input$copy_code, session$sendCustomMessage("uflu_copy", list(id = "fallback_code")))
  observeEvent(input$copied, showNotification("Copied", duration = 2))

  output$end_ui <- renderUI({
    g <- rv$game; req(g, g$finished)
    sc <- g$scenario
    s <- game_summary(g)
    es <- sc$end_screens
    outcome <- s$end_screen
    vals <- c(g$values, horizon = g$horizon)
    title <- es[[paste0(outcome, "_title")]] %||% if (outcome == "good") "Well done" else "A costly outbreak"
    text <- es[[paste0(outcome, "_text")]]
    row <- function(label, value, cls = NULL) tags$tr(class = cls, tags$th(scope = "row", label), tags$td(value))
    num <- function(x) format(round(x), big.mark = ",")
    div(class = "uflu-narrow",
      div(class = paste("uflu-outcome", paste0("uflu-", outcome)),
        tags$img(src = img_url(sc, es[[outcome]]), alt = es[[paste0(outcome, "_alt")]] %||% "", class = "uflu-outcome-img"),
        div(h1(class = "h3", title), if (!is.null(text)) md(template_fill(text, vals)))
      ),
      if (s$faded_out) div(class = "alert alert-info", sprintf("The outbreak died out in week %d.", s$weeks)),
      card(card_header("Your outbreak"), plotOutput("plot_end", height = "390px"),
           p(class = "uflu-small px-3", "The orange line shows the new infections each week, which you couldn't see during the game.")),
      card(card_header("The final count"),
        tags$table(class = "table table-sm mb-0 uflu-totals",
          tags$tbody(
            row("People infected", num(s$infections + seeds_of(sc))),
            row("Cases reported", num(s$reported_cases)),
            row("Deaths: low-risk group", num(s$deaths[["low"]])),
            row("Deaths: high-risk group", num(s$deaths[["high"]])),
            row("Deaths: total", strong(num(s$deaths[["total"]]))),
            row("Cost of measures", format_gbp(s$cost[["interventions"]])),
            row("Cost of cases", format_gbp(s$cost[["cases"]])),
            row("Cost of deaths", format_gbp(s$cost[["deaths"]])),
            row("Total cost", strong(format_gbp(s$cost[["total"]])))
          ))
      ),
      uiOutput("submit_ui"),
      div(class = "d-flex flex-wrap gap-2 mt-3 mb-4",
        actionButton("play_again", "Play again", class = "btn-primary btn-lg"),
        actionButton("choose_scenario", "Choose scenario", class = "btn-outline-secondary btn-lg"))
    )
  })
  output$plot_end <- renderPlot({
    g <- rv$game; req(g, g$finished)
    plot_game(g, final = TRUE)
  }, res = 96)

  output$submit_ui <- renderUI({
    if (!class_mode()) return(div(class = "alert alert-secondary", "Practice mode: your results weren't sent."))
    s <- rv$submit; req(s)
    switch(s$state,
      sending = div(class = "alert alert-info", role = "status", "Sending your results to your instructor\u2026"),
      sent = div(class = "alert alert-success", role = "status",
                 HTML(sprintf("Your results reached your instructor &#10003; (as <strong>%s</strong>).",
                              htmltools::htmlEscape(rv$nickname)))),
      failed = div(class = "alert alert-warning", role = "status",
        p(strong("Your results couldn't be sent."), if (nzchar(s$error)) sprintf(" (%s)", s$error)),
        p("Try again, or give your instructor this results code (copy it into the chat, or wherever they ask):"),
        tags$textarea(id = "fallback_code", class = "form-control uflu-code", rows = 3, readonly = NA, s$code),
        div(class = "d-flex gap-2 mt-2",
          actionButton("retry_send", "Try again", class = "btn-primary"),
          actionButton("copy_code", "Copy code", class = "btn-outline-secondary")))
    )
  })
  observeEvent(input$play_again, new_game())
  observeEvent(input$choose_scenario, go("start"))
}

shinyApp(ui, server)
