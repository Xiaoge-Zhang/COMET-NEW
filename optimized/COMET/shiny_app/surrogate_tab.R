# Keep the existing Shiny controls independent of the optimization inputs.
cas_search_tab <- function() {
  tabPanel("Surrogate Search", value = "surrogate",
    tags$style(HTML("
      #cas-tab {background:#f2f6f8;color:#17314b;min-height:75vh;padding:12px 0}
      #cas-tab .settings {max-width:1232px;margin:auto;padding:10px 18px;border:1px solid #d6e2e9;background:white;border-radius:9px}
      #cas-tab .controls {display:flex;align-items:flex-end;gap:12px;flex-wrap:wrap}
      #cas-tab .form-group {margin:0}
      #cas-tab label {font-weight:600;color:#39566f;font-size:13px}
      #cas-tab .btn-primary {background:#007265;border-color:#007265}
      #cas-tab details {margin-top:10px}
      #cas-tab summary {cursor:pointer;color:#305887;font-weight:600;display:list-item}
      #cas-tab details .controls {margin-top:8px}
      #cas-tab .tip {font-size:13px;color:#52697d;margin:8px 0 0}
      #cas-tab iframe {border:0;width:100%;display:block}
      #cas-tab .err {color:#983b1b;margin-top:6px}
    ")),
    tags$script(HTML("
      window.addEventListener('message',function(event){
        const frame=document.getElementById('cas-frame');
        if (frame && event.source===frame.contentWindow && Number.isFinite(event.data?.casHeight)){
          frame.style.height=Math.max(300,Math.min(3500,event.data.casHeight+10))+'px';
        }
      });
    ")),
    tags$div(id = "cas-tab",
      tags$div(class = "settings",
        tags$div(class = "controls",
          numericInput("cas_seed", "Seed", 20261220, min = 0, max = 2147483647, step = 1, width = "140px"),
          numericInput("cas_limit", "Distance allowance (%)", 5, min = 0, max = 100, step = .5, width = "160px"),
          numericInput("cas_reps", "Initial replicates", 25, min = 2, max = 1000, step = 1, width = "130px"),
          numericInput("cas_max", "Adaptive maximum", 1000, min = 2, max = 5000, step = 1, width = "142px"),
          actionButton("cas_run", "Run search", class = "btn-primary"),
          downloadButton("cas_report", "Save interactive report")
        ),
        tags$details(tags$summary("Search design and validation"),
          tags$div(class = "controls",
            numericInput("cas_initial", "Initial settings", 75, min = 2, max = 387, step = 1, width = "132px"),
            numericInput("cas_batches", "Batches", 12, min = 0, max = 48, step = 1, width = "105px"),
            numericInput("cas_batch", "Policies per batch", 8, min = 1, max = 50, step = 1, width = "145px"),
            numericInput("cas_validation", "Fresh draws per finalist", 1000, min = 2, max = 5000, step = 1, width = "176px")
          ),
          tags$p(class = "tip", "The 387 Amended-CAS settings supply independent synthetic samples. The optimizer adds replications to resolve close comparisons. A separate sample tests up to two policies against the default.")
        ),
        tags$p(class = "tip", "This demo uses historical distributions. Change settings and run the search to replace the report below."),
        tags$div(class = "err", role = "alert", textOutput("cas_error"))
      ),
      uiOutput("cas_result")
    )
  )
}

cas_search_server <- function(input, output, session, app_dir, data) {
  # Use checked-out R code in the project, or an installed COMETopt when the
  # Shiny folder is deployed separately. Load only when this tab is opened.
  runner <- new.env(parent = environment())
  report <- reactiveVal(NULL)
  error <- reactiveVal("")
  output$cas_error <- renderText(error())
  execute <- function() {
    error("")
    tryCatch({
      if (is.null(runner$src)) {
        local_files <- file.path(app_dir, "..", "R", c("surrogate_data.R", "surrogate_gp.R", "surrogate.R"))
        if (all(file.exists(local_files))) {
          for (f in local_files) sys.source(f, envir = runner)
        } else if (requireNamespace("COMETopt", quietly = TRUE) &&
                   "optimize_cas" %in% getNamespaceExports("COMETopt")) {
          runner$cas_replay_source <- getExportedValue("COMETopt", "cas_replay_source")
          runner$optimize_cas <- getExportedValue("COMETopt", "optimize_cas")
        } else stop("Open the app from the project or install the updated COMETopt package.")
        sys.source(file.path(app_dir, "surrogate_report.R"), envir = runner)
        runner$src <- runner$cas_replay_source(params = data$params, skew = data$skew)
      }
      args <- list(seed = input$cas_seed, initial = input$cas_initial,
                   batches = input$cas_batches, batch_size = input$cas_batch,
                   reps = input$cas_reps, max_reps = input$cas_max,
                   validation_reps = input$cas_validation, distance_pct = input$cas_limit)
      if (any(!vapply(args, function(x) length(x) == 1L && is.finite(x), logical(1))))
        stop("Enter a number for every search setting.")
      if (args$reps > 1000 || args$max_reps > 5000 || args$validation_reps > 5000 ||
          args$batches > 48 || args$batch_size > 50)
        stop("For larger experiments use optimize_cas() in R.")
      withProgress(message = "Running policy search", value = 0, {
        tick <- 0
        args$progress <- function(title, total, ids, added) {
          tick <<- tick + 1
          setProgress(value = if (title == "Independent validation") .96 else min(.90,tick/(args$batches+6)),
                      detail = sprintf("%s  |  %s replications completed", title, format(total, big.mark = ",")))
        }
        result <- do.call(runner$optimize_cas, c(list(source = runner$src), args))
        html <- runner$cas_report_html(result, app_dir)
        report(list(html = html, seed = args$seed))
      })
    }, error = function(e) error(paste("Search failed.", conditionMessage(e))))
  }
  observeEvent(input$main_nav, {
    if (identical(input$main_nav, "surrogate") && is.null(report())) execute()
  })
  observeEvent(input$cas_run, execute())
  output$cas_result <- renderUI({
    r <- req(report())
    tags$iframe(id = "cas-frame", title = "Surrogate search results and draw log",
                sandbox = "allow-scripts allow-downloads", height = "1020", srcdoc = r$html)
  })
  output$cas_report <- downloadHandler(
    filename = function() paste0("COMET-search-", req(report())$seed, ".html"),
    contentType = "text/html",
    content = function(file) writeLines(enc2utf8(req(report())$html), file, useBytes = TRUE)
  )
}
