# SPDX-License-Identifier: GPL-3.0-or-later
# UFlu student client — Phase 0 spike. Proves: uflusim (Rcpp, WebAssembly) loads
# in Shinylive; join by link/QR or typed code; POST results to the relay Worker.
library(shiny)
suppressPackageStartupMessages(library(bslib))
library(uflusim)

RELAY_URL <- "https://uflu-relay.RELAY_SUBDOMAIN.workers.dev"  # set by tools/build_client.R

ui <- page_fluid(
  theme = bs_theme(version = 5),
  tags$head(tags$script(src = "uflu.js")),
  h2("UFlu — Phase 0 test"),
  layout_columns(col_widths = breakpoints(sm = 12, lg = c(6, 6)),
    card(card_header("1. Join a class"),
      uiOutput("join_status"),
      textInput("code", "Class code", placeholder = "e.g. K7Q2XD"),
      actionButton("lookup", "Join", class = "btn-primary")
    ),
    card(card_header("2. Run the simulator (Rcpp in your browser)"),
      numericInput("seed", "Seed", 2027, min = 1),
      actionButton("run", "Run"),
      verbatimTextOutput("info")
    )
  ),
  card(card_header("3. Send result to the instructor"),
    actionButton("submit", "Submit", class = "btn-success"),
    textOutput("submit_status")
  )
)

server <- function(input, output, session) {
  join <- reactiveVal(list(session = "", route = "none"))
  pending_route <- reactiveVal("code")

  check_code <- function(code, route) {
    pending_route(route)
    session$sendCustomMessage("uflu_lookup", list(relay = RELAY_URL, code = code))
  }

  observeEvent(input$url_params, {
    code <- toupper(gsub("[^A-Za-z0-9]", "", input$url_params$session %||% ""))
    if (nzchar(code)) {
      updateTextInput(session, "code", value = code)
      check_code(code, "link")
    }
  })

  observeEvent(input$lookup, {
    check_code(toupper(gsub("[^A-Za-z0-9]", "", input$code)), "code")
  })

  observeEvent(input$lookup_result, {
    r <- input$lookup_result
    if (isTRUE(r$ok)) {
      join(list(session = toupper(r$code), route = pending_route()))
      session$sendCustomMessage("uflu_hello", list(relay = RELAY_URL, session = toupper(r$code)))
    } else {
      showNotification(paste("Could not join:", r$error %||% r$status), type = "error")
    }
  })

  output$join_status <- renderUI({
    j <- join()
    if (!nzchar(j$session)) p("Not joined — practice mode.")
    else p("Joined class ", strong(j$session), " ✓ (via ", j$route, ")")
  })

  info <- eventReactive(input$run, spike_info(as.integer(input$seed)))
  output$info <- renderPrint(str(info()))

  observeEvent(input$submit, {
    j <- join()
    if (!nzchar(j$session)) { showNotification("Join a class first.", type = "warning"); return() }
    if (input$run == 0) { showNotification("Run the simulator first.", type = "warning"); return() }
    body <- jsonlite::toJSON(list(
      schema = 0, session = j$session, nickname = "spike-tester", join_route = j$route,
      info = info(), load_ms = input$client_meta$load_ms, user_agent = input$client_meta$ua
    ), auto_unbox = TRUE)
    session$sendCustomMessage("uflu_post", list(url = paste0(RELAY_URL, "/s/", j$session, "/submit"),
                                                body = as.character(body)))
  })

  output$submit_status <- renderText({
    r <- input$post_result; req(r)
    if (isTRUE(r$ok)) paste("Received by instructor ✓ (id", r$id, ")")
    else paste("Failed:", r$error %||% r$status)
  })
}

shinyApp(ui, server)
