library(shiny)
library(ggplot2)
source("functions.R", local = TRUE)
source("analysis.R", local = TRUE)

# Brand colours.
teal <- "#2F7F7B"
red <- "#B02339"
green <- "#216B3E"

ui <- fluidPage(
  title = "Residue Explorer - ThinTin Toy Traders",
  lang = "en",
  tags$head(tags$link(rel = "stylesheet", type = "text/css", href = "style.css")),
  tags$a(href = "#results", class = "skip-link", "Skip to results"),
  tags$header(class = "brand-header",
    tags$p(class = "brand-name", "THINTIN TOY TRADERS / QUALITY TEAM"),
    h1("Residue Explorer"),
    tags$p("Review lubricant residue, investigate flagged readings and prepare reports.")
  ),
  sidebarLayout(
    sidebarPanel(width = 3,
      h2("1. Set up analysis"),
      htmltools::tagQuery(
        fileInput("file", "Upload site CSV",
                  accept = c(".csv", "text/csv"),
                  buttonLabel = "Browse",
                  placeholder = "No file selected")
      )$
        find("input.form-control")$
        addAttrs(`aria-label` = "Selected CSV filename")$
        allTags(),
      tags$p(class = "small-note", "First column: date (YYYY-MM-DD). Other columns: product results in µg per part. Blank cells are not production results."),
      tags$div(role = "status", `aria-live` = "polite", textOutput("file_status")),
      # Show product and rule controls only when a valid file is available.
      conditionalPanel(
        condition = "output.data_ready === 'ready'",
        selectInput("product", "Product", choices = character(0), selectize = FALSE),
        dateInput("start", "Start date (inclusive)", format = "yyyy-mm-dd", weekstart = 1),
        dateInput("end", "End date (inclusive)", format = "yyyy-mm-dd", weekstart = 1),
        actionButton("full_range", "Use full file date range"),
        tags$hr(),
        h2("Investigation rules"),
        numericInput("run_threshold", "Run threshold (µg per part)", 70, min = 0),
        numericInput("run_length", "Minimum consecutive results", 3, min = 1, step = 1),
        numericInput("single_threshold", "Single-result threshold (µg per part)", 140, min = 0),
        actionButton("reset_rules", "Reset to default rules"),
        tags$p(class = "small-note", "Above means strictly greater than the threshold. Runs are based on consecutive production results in the entire uploaded file.")
      ),
      tags$hr(),
      tags$p(class = "small-note", "Changes are session-only. Your original CSV is never modified. Uploading a file clears all review decisions.")
    ),
    mainPanel(width = 9,
      tags$main(id = "results", tabindex = "-1",
        # Show instructions until the server confirms a valid upload.
        conditionalPanel(
          condition = "output.data_ready !== 'ready'",
          tags$section(class = "panel-card", `aria-labelledby` = "welcome-heading",
            h2(id = "welcome-heading", "Welcome to Residue Explorer"),
            tags$p("Explore lubricant residue measurements and investigate production readings using your site's testing data."),
            tags$hr(),
            h3("Getting started"),
            tags$ol(
              tags$li("Upload your site's CSV file using the sidebar."),
              tags$li("Select the product you wish to analyse."),
              tags$li("Choose your reporting date range."),
              tags$li("Review and investigate flagged readings."),
              tags$li("Download plots for your quality reports.")
            ),
            tags$hr(),
            h3("Default investigation rules"),
            tags$ul(
              tags$li("Any individual reading above 140 µg per part."),
              tags$li("Three or more consecutive readings above 70 µg per part.")
            ),
            tags$p("All investigation thresholds can be adjusted in the sidebar.")
          )
        ),
        # Both existing analysis sections are inside this conditional panel.
        conditionalPanel(
          condition = "output.data_ready === 'ready'",
          tags$section(class = "panel-card", `aria-labelledby` = "trend-heading",
            h2(id = "trend-heading", "2. Review results over time"),
            tags$div(role = "status", `aria-live` = "polite", textOutput("period_status")),
            plotOutput("trend", height = "400px", click = "trend_click"),
            tags$p(class = "small-note", "Green circles: not flagged. Red triangles: investigate. Teal crosses: excluded. Excluded readings remain visible for audit but are not used in the statistics below."),
            uiOutput("trend_download"),
            h3("Inspect a reading"),
            tags$p("Click a point above or choose a reading below using the keyboard or mouse."),
            selectInput("review_row", "Reading (date, original data row and residue)",
                        choices = c("Choose a reading" = ""), selectize = FALSE, width = "100%"),
            tableOutput("selected_table"),
            tags$div(class = "button-row",
              actionButton("exclude", "Exclude selected flagged reading"),
              actionButton("restore", "Keep / restore selected reading"),
              actionButton("restore_all", "Reset review for this product")
            ),
            tags$div(role = "status", `aria-live` = "polite", textOutput("review_message")),
            tags$details(
              tags$summary("Show all readings in the selected period (table alternative to plot)"),
              tags$p("Data row counts from 1 after the header; CSV row includes the header as row 1. Flags refer to the original production sequence."),
              tableOutput("all_readings")
            )
          ),
          tags$section(class = "panel-card", `aria-labelledby` = "summary-heading",
            h2(id = "summary-heading", "3. Analyse included results"),
            fluidRow(
              column(4, tags$div(class = "metric", h3("Included results"), textOutput("included_n"))),
              column(4, tags$div(class = "metric", h3("Exactly zero residue"), textOutput("zero_n"))),
              column(4, tags$div(class = "metric", h3("Positive results"), textOutput("positive_n")))
            ),
            tags$div(class = "small-note", role = "status", `aria-live` = "polite",
              textOutput("residue_split")
            ),
            h3("Positive residue density"),
            tags$div(role = "status", `aria-live` = "polite", textOutput("density_summary")),
            plotOutput("density", height = "350px"),
            tags$p(class = "small-note", "Kernel density estimate of included positive readings only. Smoothing can extend the curve below zero; this does not mean negative residue was measured."),
            uiOutput("density_download"),
            tags$div(class = "test-box",
              h3("Anderson–Darling normality test"),
              tags$div(role = "status", `aria-live` = "polite", textOutput("ad_value")),
              textOutput("ad_explanation")
            )
          )
        ) # End analysis conditionalPanel
      )
    )
  )
)

server <- function(input, output, session) {
  # Values inside server are private to one session.
  uploaded <- reactiveVal(NULL)
  upload_error <- reactiveVal("")
  upload_id <- reactiveVal(0L)
  decisions <- reactiveVal(list())
  review_message <- reactiveVal("")

  # Send an explicit visibility state to conditionalPanel in the browser.
  output$data_ready <- renderText({
    if (is.null(uploaded())) "waiting" else "ready"
  })
  outputOptions(output, "data_ready", suspendWhenHidden = FALSE)

  # Upload is an event. Read the file once and reset file-specific decisions.
  observeEvent(input$file, {
    decisions(list())
    review_message("")
    upload_id(upload_id() + 1L)
    updateSelectInput(session, "review_row", choices = c("Choose a reading" = ""))
    result <- tryCatch(read_residue_file(input$file$datapath), error = identity)
    if (inherits(result, "error")) {
      uploaded(NULL)
      upload_error(conditionMessage(result))
      updateSelectInput(session, "product", choices = character(0))
    } else {
      upload_error("")
      uploaded(result)
      products <- names(result)[-1]
      dates <- range(result[[1]])
      # Wait for updated client inputs rather than use old product/date values.
      freezeReactiveValue(input, "product")
      freezeReactiveValue(input, "start")
      freezeReactiveValue(input, "end")
      updateSelectInput(session, "product", choices = products, selected = products[1])
      updateDateInput(session, "start", value = dates[1], min = dates[1], max = dates[2])
      updateDateInput(session, "end", value = dates[2], min = dates[1], max = dates[2])
    }
  }, priority = 100)

  output$file_status <- renderText({
    if (nzchar(upload_error())) return(paste("Unable to load file:", upload_error()))
    d <- uploaded()
    if (is.null(d)) return("Upload a CSV to begin.")
    paste(input$file$name, "—", nrow(d), "data rows;", ncol(d) - 1L, "product(s).")
  })

  data <- reactive({
    validate(need(!is.null(uploaded()), if (nzchar(upload_error())) {
      paste("Upload a valid CSV:", upload_error())
    } else "Upload a site CSV to begin."))
    uploaded()
  })

  observeEvent(input$full_range, {
    d <- uploaded()
    if (!is.null(d)) {
      dates <- range(d[[1]])
      updateDateInput(session, "start", value = dates[1])
      updateDateInput(session, "end", value = dates[2])
    }
  })

  observeEvent(input$reset_rules, {
    updateNumericInput(session, "run_threshold", value = 70)
    updateNumericInput(session, "run_length", value = 3)
    updateNumericInput(session, "single_threshold", value = 140)
  })

  # 1. Select product, remove blanks and order by production date.
  production <- reactive({
    d <- data()
    req(input$product)
    validate(need(input$product %in% names(d)[-1], "Select a product from the uploaded file."))
    product_results(d, input$product)
  })

  # 2. Apply the client's rule to the entire original production sequence.
  rules <- reactive({
    r <- input$run_threshold
    n <- input$run_length
    s <- input$single_threshold
    valid_number <- function(x) length(x) == 1L && is.finite(x) && x >= 0
    validate(
      need(valid_number(r) && valid_number(s), "Enter finite, non-negative residue thresholds."),
      need(valid_number(n) && n >= 1 && n == floor(n), "Minimum consecutive results must be a positive whole number.")
    )
    list(run_threshold = r, run_length = n, single_threshold = s)
  })

  flagged_history <- reactive({
    r <- rules()
    flag_results(production(), r$run_threshold, r$run_length, r$single_threshold)
  })

  # 3. Filter to the inclusive reporting dates after flagging.
  period <- reactive({
    x <- flagged_history()
    start <- input$start
    end <- input$end
    validate(need(length(start) == 1L && !is.na(start) &&
                  length(end) == 1L && !is.na(end), "Enter both reporting dates."),
             need(start <= end, "Start date must be on or before end date."))
    x <- report_results(x, start, end)
    # A key includes upload and product identity, avoiding stale row selections.
    # The explicit empty vector avoids introducing phantom rows.
    prefix <- paste(upload_id(), match(input$product, names(data())), sep = ":")
    x$key <- if (nrow(x)) paste(prefix, x$row, sep = ":") else character(0)
    x$day <- as.numeric(x$date)
    x
  })

  # 4. Apply reversible review decisions. Do not re-run flag_points on exclusions.
  reviewed <- reactive({
    x <- period()
    review <- decisions()[[input$product]]
    mark_exclusions(x, review$excluded, review$kept)
  })
  included <- reactive({
    x <- reviewed()
    x[!x$excluded, , drop = FALSE]
  })
  positive <- reactive(positive_results(reviewed()))
  test_result <- reactive(ad_result(positive()))

  output$period_status <- renderText({
    x <- reviewed()
    if (!nrow(x)) return("No production readings for this product in the selected dates.")
    sprintf("%s | %s to %s | %d readings, %d flagged in original sequence, %d excluded.",
            input$product, format(input$start), format(input$end), nrow(x), sum(x$flagged), sum(x$excluded))
  })

  # Shared ggplot theme for on-screen plots and PNGs.
  report_theme <- function() {
    theme_minimal(base_size = 15) +
      theme(text = element_text(colour = teal),
            plot.title = element_text(size = 16, face = "bold"),
            plot.subtitle = element_text(size = 13),
            axis.title = element_text(size = 14),
            axis.text = element_text(colour = teal, size = 12),
            legend.text = element_text(colour = teal, size = 12),
            plot.background = element_rect(fill = "white", colour = NA),
            panel.background = element_rect(fill = "white", colour = NA),
            panel.grid.minor = element_blank(),
            panel.grid.major = element_line(colour = "#E5E5E5"),
            legend.position = "bottom")
  }

  trend_plot <- reactive({
    x <- reviewed()
    validate(need(nrow(x) > 0, "No production readings in this date range."))
    r <- rules()
    limits <- data.frame(value = c(r$run_threshold, r$single_threshold),
                         rule = c("Run threshold", "Single threshold"))
    # Numeric day is the underlying R Date scale; labels remain readable dates.
    # It also makes the coordinates for nearPoints() unambiguous.
    ggplot(x, aes(x = day, y = residue)) +
      geom_hline(data = limits, aes(yintercept = value, linetype = rule),
                 colour = teal, linewidth = 0.65) +
      geom_point(aes(colour = status, shape = status), size = 3.3, stroke = 1.1) +
      scale_colour_manual(name = NULL, values = c("Not flagged" = green,
                          "Investigate" = red, "Excluded" = teal)) +
      scale_shape_manual(name = NULL, values = c("Not flagged" = 16,
                         "Investigate" = 17, "Excluded" = 4)) +
      scale_linetype_manual(name = NULL,
                            values = c("Run threshold" = "dashed",
                                       "Single threshold" = "dotdash"),
                            breaks = c("Run threshold", "Single threshold"),
                            labels = c(paste0("Run threshold: ", r$run_threshold, " µg"),
                                       paste0("Single threshold: ", r$single_threshold, " µg"))) +
      scale_x_continuous(breaks = function(z) as.numeric(
                           pretty(as.Date(z, origin = "1970-01-01"), n = 6)
                         ),
                         labels = function(z) {
        format(as.Date(z, origin = "1970-01-01"), "%d %b %y")
      }) +
      labs(title = paste("Lubricant residue —", input$product),
           subtitle = paste(input$start, "to", input$end),
           x = "Production date", y = "Residue (µg per part)") +
      report_theme() + theme(legend.box = "vertical")
  })

  output$trend <- renderPlot(trend_plot(), alt = paste(
    "Time plot of residue on production days. Red triangles indicate readings to investigate,",
    "green circles are not flagged, and teal crosses are excluded.",
    "All dates, values, and statuses are available in the readings table below."))

  # The same row can be chosen by keyboard through the native selectInput.
  # This observer updates available choices, but preserves a still-valid selection.
  observeEvent(period(), {
    x <- period()
    labels <- sprintf("%s | data row %d | %s µg", format(x$date, "%Y-%m-%d"), x$row, x$residue)
    choices <- c("Choose a reading" = "", setNames(x$key, labels))
    old <- isolate(input$review_row)
    selected <- if (length(old) == 1L && old %in% x$key) old else ""
    updateSelectInput(session, "review_row", choices = choices, selected = selected)
  })

  observeEvent(input$trend_click, {
    x <- reviewed()
    req(nrow(x) > 0)
    hit <- nearPoints(x, input$trend_click, xvar = "day", yvar = "residue",
                      threshold = 12, maxpoints = 1)
    if (nrow(hit)) updateSelectInput(session, "review_row", selected = hit$key[1])
  })

  selected <- reactive({
    x <- reviewed()
    key <- input$review_row
    if (is.null(key)) key <- ""
    x[x$key %in% key, , drop = FALSE]
  })

  reading_table <- function(x) {
    data.frame(Date = format(x$date, "%Y-%m-%d"),
               `Data row` = x$row, `CSV row (header = 1)` = x$row + 1L,
               `Residue (µg per part)` = x$residue,
               `Flagged by current rules` = ifelse(x$flagged, "Yes", "No"),
               `Review decision` = x$decision, check.names = FALSE)
  }
  output$selected_table <- renderTable({
    x <- selected()
    validate(need(nrow(x) == 1L, "Select a reading on the plot or from the list."))
    reading_table(x)
  }, rownames = FALSE, digits = 0, width = "100%")
  output$all_readings <- renderTable({
    x <- reviewed()
    validate(need(nrow(x) > 0L, "No readings to display."))
    reading_table(x)
  }, rownames = FALSE, digits = 0, width = "100%")

  # Events modify the stored row IDs, never the uploaded dataset.
  observeEvent(input$exclude, {
    x <- tryCatch(selected(), shiny.silent.error = function(e) NULL)
    if (is.null(x)) {
      review_message("Upload a valid file and select a product, valid dates and rules first.")
      return()
    }
    if (nrow(x) != 1L) {
      review_message("Select a reading first.")
    } else if (x$excluded) {
      review_message("This reading is already excluded.")
    } else if (!x$flagged) {
      review_message("Only readings flagged for investigation can be excluded.")
    } else {
      all_decisions <- decisions()
      review <- all_decisions[[input$product]]
      review$excluded <- union(review$excluded, x$row)
      review$kept <- setdiff(review$kept, x$row)
      all_decisions[[input$product]] <- review
      decisions(all_decisions)
      review_message(paste("Excluded data row", x$row, "from the analysis. You can restore it at any time."))
    }
  })
  observeEvent(input$restore, {
    x <- tryCatch(selected(), shiny.silent.error = function(e) NULL)
    if (is.null(x)) {
      review_message("Upload a valid file and select a product, valid dates and rules first.")
      return()
    }
    if (nrow(x) != 1L) {
      review_message("Select a reading first.")
    } else {
      all_decisions <- decisions()
      review <- all_decisions[[input$product]]
      review$excluded <- setdiff(review$excluded, x$row)
      if (x$flagged || x$excluded) review$kept <- union(review$kept, x$row)
      all_decisions[[input$product]] <- review
      decisions(all_decisions)
      review_message(paste("Data row", x$row, "is included in the analysis."))
    }
  })
  observeEvent(input$restore_all, {
    req(data(), input$product)
    all_decisions <- decisions()
    all_decisions[[input$product]] <- NULL
    decisions(all_decisions)
    review_message(paste("All readings for", input$product, "have been restored and review decisions cleared, including outside the reporting dates."))
  })
  observeEvent(list(input$product, input$start, input$end,
                    input$run_threshold, input$run_length, input$single_threshold), {
    review_message("")
  }, ignoreInit = TRUE)
  output$review_message <- renderText(review_message())

  # 5. All report statistics use the same included data.
  output$included_n <- renderText(nrow(included()))
  output$zero_n <- renderText(sum(included()$residue == 0))
  output$positive_n <- renderText(length(positive()))

  # Context for the count cards: percentages use included readings only.
  output$residue_split <- renderText({
    x <- included()
    n <- nrow(x)
    if (n == 0L) return("No included readings; percentages are not available.")
    sprintf("Of the %d included readings: %.1f%% had exactly zero residue; %.1f%% had positive residue.",
            n, 100 * sum(x$residue == 0) / n,
            100 * sum(x$residue > 0) / n)
  })
  output$density_summary <- renderText({
    v <- positive()
    if (!length(v)) return("No positive, included results in this period.")
    if (length(v) == 1L) return("One positive, included result; at least two are needed for a density plot.")
    sprintf("%d positive results | minimum %s | median %s | maximum %s µg per part.",
            length(v), min(v), median(v), max(v))
  })

  density_plot <- reactive({
    v <- positive()
    validate(need(length(v) >= 2L, "At least two positive, included readings are needed for a density plot."))
    ggplot(data.frame(residue = v), aes(x = residue)) +
      geom_density(fill = "#FFF9FB", colour = teal, linewidth = 1.1) +
      labs(title = paste("Positive residue density —", input$product),
           subtitle = paste(input$start, "to", input$end, "| n =", length(v)),
           x = "Residue (µg per part)", y = "Density") + report_theme()
  })
  output$density <- renderPlot(density_plot(), alt = paste(
    "Kernel density plot of positive included lubricant residue readings.",
    "The text above gives the sample size, minimum, median and maximum.",
    "The readings table contains the original values and inclusion statuses."))

  output$ad_value <- renderText({
    result <- test_result()
    if (is.na(result$p)) return(paste("Not available:", result$message))
    paste("p-value =", format.pval(result$p, digits = 4, eps = 1e-16))
  })
  output$ad_explanation <- renderText({
    if (is.na(test_result()$p)) return("")
    "Tests normality of positive, included readings, not compliance with residue limits. A small p-value is evidence against normality; a large p-value does not prove normality."
  })

  # 6. Export the exact plots used in the UI as report-ready PNGs.
  output$trend_download <- renderUI({
    if (nrow(reviewed())) downloadButton("save_trend", "Download time plot (PNG)", icon = NULL)
  })
  output$density_download <- renderUI({
    if (length(positive()) >= 2L) downloadButton("save_density", "Download density plot (PNG)", icon = NULL)
  })
  report_filename <- function(type) {
    product <- gsub("[^[:alnum:]_-]", "_", input$product)
    paste0(product, "_", input$start, "_", input$end, "_", type, ".png")
  }
  output$save_trend <- downloadHandler(
    filename = function() report_filename("time"), contentType = "image/png",
    content = function(file) ggsave(file, plot = trend_plot(), device = "png",
                                   width = 10, height = 5.6, dpi = 300, bg = "white")
  )
  output$save_density <- downloadHandler(
    filename = function() report_filename("density"), contentType = "image/png",
    content = function(file) ggsave(file, plot = density_plot(), device = "png",
                                   width = 10, height = 5, dpi = 300, bg = "white")
  )
}

shinyApp(ui = ui, server = server)
